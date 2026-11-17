package cleaner.service

import cleaner.model._
import cleaner.model.AppError._
import cleaner.domain.Rules
import cleaner.storage.{FileSystem, Repository}
import java.nio.file._
import java.util.UUID

case class Change(session: Session, warnings: List[AppError] = Nil, completed: Int = 0)

class Application(val repository: Repository) {
  private def record(data: AppState, operation: String, target: String, detail: String): AppState =
    data.copy(history = data.history :+ HistoryEntry(UUID.randomUUID().toString, System.currentTimeMillis(),
      operation, target, "success", detail))

  private def save(session: Session): Either[AppError, Unit] = repository.saveState(session.config, session.data)

  private def recover(c: AppConfig, data: AppState): Either[AppError, AppState] = {
    val recovered = data.quarantine.foldLeft[Either[AppError, List[QuarantineEntry]]](Right(Nil)) { (acc, e) =>
      acc.flatMap { items =>
        Safety.quarantinePath(e, c).flatMap { p =>
          FileSystem.attempt("восстановление журнала", p.toString) {
            val exists = Files.exists(p, LinkOption.NOFOLLOW_LINKS)
            if (e.status == "moving" && !exists && Files.exists(Paths.get(e.originalPath))) None
            else if (Set("restoring", "deleting")(e.status) && !exists) None
            else Some(e.copy(status = "waiting"))
          }.map(item => items ++ item)
        }
      }
    }.map(items => data.copy(quarantine = items))
    recovered.flatMap(s => if (s != data) repository.saveState(c, s).map(_ => s) else Right(s))
  }

  def load(): Either[AppError, Session] = for {
    c <- repository.loadConfig()
    data <- repository.loadState(c)
    recovered <- recover(c, data)
  } yield Session(c, recovered, None)

  def reload(): Either[AppError, Session] = load()

  def changeRoot(s: Session, root: SearchRoot, edit: Boolean): Either[AppError, Session] = for {
    checked <- Rules.upsertRoot(s.config, root, edit)
    path <- Safety.root(root, checked)
    normalized = root.copy(path = path.toString)
    c <- Rules.upsertRoot(s.config, normalized, edit)
    _ <- repository.saveConfig(c)
  } yield s.copy(config = c, scan = None)

  def removeRoot(s: Session, id: String): Either[AppError, Session] = for {
    c <- Rules.removeRoot(s.config, id)
    _ <- repository.saveConfig(c)
  } yield s.copy(config = c, scan = None)

  def scan(s: Session): Either[AppError, Change] = Scanner.scan(s.config, System.currentTimeMillis()).map { result =>
    val data = record(s.data, "scan", "roots", "Найдено: " + result.snapshot.candidates.size)
    val next = s.copy(scan = Some(result.snapshot), data = data)
    Change(next, result.warnings ++ save(next).left.toOption.toList, result.snapshot.reports.size)
  }

  def select(s: Session, selection: Selection): Either[AppError, Session] =
    s.scan.toRight(ActionUnavailable).flatMap(Rules.select(_, selection)).map(x => s.copy(scan = Some(x)))

  // The staged record is durable before a destructive filesystem operation begins.
  // If the final write fails, startup reconciles moving/restoring/deleting with the filesystem.
  private def journal(before: Session, staged: Session, after: Session)(io: => Either[AppError, Unit]): Either[AppError, Change] =
    save(staged).flatMap { _ => io match {
      case Right(_) => Right(Change(after, save(after).left.toOption.toList, 1))
      case Left(error) => save(before) match {
        case Right(_) => Left(error)
        case Left(saveError) => Right(Change(staged, List(error, saveError)))
      }
    }}

  private def batch(s: Session, ids: List[String])(step: (Session, String) => Either[AppError, Change]): Change =
    ids.foldLeft(Change(s)) { (acc, id) =>
      step(acc.session, id).fold(e => acc.copy(warnings = acc.warnings :+ e),
        next => Change(next.session, acc.warnings ++ next.warnings, acc.completed + next.completed))
    }

  def moveSelected(s: Session): Either[AppError, Change] =
    if (s.selected.isEmpty) Left(NoSelection)
    else Right(batch(s, s.selected.map(_.path)) { (current, path) => for {
      candidate <- current.candidates.find(_.path == path).toRight(CandidateNotFound(path))
      entry <- Quarantine.prepare(candidate, current.config, System.currentTimeMillis())
      staged = current.copy(data = current.data.copy(quarantine = current.data.quarantine :+ entry.copy(status = "moving")))
      nextData = record(current.data.copy(quarantine = current.data.quarantine :+ entry), "quarantine", path, entry.id)
      nextScan = current.scan.map(x => x.copy(candidates = x.candidates.filterNot(_.path == path), selected = x.selected - path))
      next = current.copy(data = nextData, scan = nextScan)
      result <- journal(current, staged, next) {
        Safety.quarantinePath(entry, current.config).flatMap(dest => Quarantine.move(Paths.get(path), dest))
      }
    } yield result })

  def restore(s: Session, id: String, target: RestoreTarget): Either[AppError, Change] =
    if (target == RestoreTarget.ReplaceFile) replaceRestore(s, id) else for {
    entry <- s.data.quarantine.find(_.id == id).toRight(EntryNotFound(id))
    paths <- Quarantine.validateRestore(entry, target, s.config)
    (source, dest) = paths
    staged = s.copy(data = s.data.copy(quarantine = s.data.quarantine.map(e =>
      if (e.id == id) e.copy(status = "restoring") else e)))
    next = s.copy(data = record(s.data.copy(quarantine = s.data.quarantine.filterNot(_.id == id)),
      "restore", dest.toString, id), scan = None)
    result <- journal(s, staged, next) {
      Quarantine.move(source, dest)
    }
  } yield result

  def replaceRestore(s: Session, id: String): Either[AppError, Change] = for {
    entry <- s.data.quarantine.find(_.id == id).toRight(EntryNotFound(id))
    paths <- Quarantine.validateRestore(entry, RestoreTarget.ReplaceFile, s.config)
    (_, dest) = paths
    size <- FileSystem.size(dest)
    now = System.currentTimeMillis()
    backupId = UUID.randomUUID().toString
    backup = entry.copy(id = backupId, originalPath = dest.toString,
      quarantinePath = Paths.get(s.config.quarantineDirectory, backupId, dest.getFileName.toString).toString,
      objectType = "file", size = size, movedAt = now, retentionDays = s.config.defaultRetentionDays,
      deleteAfter = now + s.config.defaultRetentionDays.toLong * 86400000L, status = "moving")
    staged = s.copy(data = s.data.copy(quarantine = s.data.quarantine :+ backup))
    backed <- journal(s, staged, staged.copy(data = staged.data.copy(quarantine = staged.data.quarantine.map(e =>
      if (e.id == backupId) e.copy(status = "waiting") else e)))) {
      Safety.quarantinePath(backup, s.config).flatMap(p => Quarantine.move(dest, p))
    }
    restored <- if (backed.completed == 0) Right(backed)
      else restore(backed.session, id, RestoreTarget.Original).map(r => r.copy(warnings = backed.warnings ++ r.warnings))
        .fold(e => Right(Change(backed.session, backed.warnings :+ e)), r => Right(r))
  } yield restored

  def purge(s: Session, ids: List[String]): Either[AppError, Change] =
    if (ids.isEmpty) Left(ActionUnavailable)
    else Right(batch(s, ids.distinct) { (current, id) => for {
      entry <- current.data.quarantine.find(_.id == id).toRight(EntryNotFound(id))
      _ <- Either.cond(entry.deleteAfter <= System.currentTimeMillis(), (), NotExpired(id))
      path <- Safety.quarantinePath(entry, current.config)
      staged = current.copy(data = current.data.copy(quarantine = current.data.quarantine.map(e =>
        if (e.id == id) e.copy(status = "deleting") else e)))
      next = current.copy(data = record(current.data.copy(quarantine = current.data.quarantine.filterNot(_.id == id)),
        "delete", entry.originalPath, id))
      result <- journal(current, staged, next)(FileSystem.deleteTree(path))
    } yield result })

  def extend(s: Session, id: String, days: Int): Either[AppError, Session] = for {
    entry <- s.data.quarantine.find(_.id == id).toRight(EntryNotFound(id))
    changed <- Rules.extend(entry, days)
    data = record(s.data.copy(quarantine = s.data.quarantine.map(e => if (e.id == id) changed else e)),
      "extend", id, days.toString)
    next = s.copy(data = data)
    _ <- save(next)
  } yield next

  def saveAll(s: Session): Either[AppError, Unit] =
    repository.saveConfig(s.config).flatMap(_ => save(s))
}
