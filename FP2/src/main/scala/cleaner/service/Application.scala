package cleaner.service

import cleaner.IO
import cleaner.model.{AppError, Selection, RestoreTarget, SearchRoot, QuarantineEntry, HistoryEntry, AppState, AppConfig, Session}
import cleaner.model.AppError.{CandidateNotFound, EntryNotFound, NotExpired, NoSelection, ActionUnavailable}
import cleaner.domain.Rules
import cleaner.storage.{FileSystem, Repository}
import java.nio.file.{Files, Paths, LinkOption}
import java.util.UUID

case class Change(session: Session, warnings: List[AppError] = List.empty, completed: Int = 0)

class Application(val repository: Repository) {
  private def record(data: AppState, operation: String, target: String, detail: String): AppState = {
    val entry = HistoryEntry(
      UUID.randomUUID().toString, System.currentTimeMillis(), operation, target, "success", detail
    )
    data.copy(history = data.history :+ entry)
  }

  private def save(session: Session): Either[AppError, Unit] = repository.saveState(session.config, session.data)

  private def recover(c: AppConfig, data: AppState): Either[AppError, AppState] = {
    val recovered = data.quarantine.foldLeft[Either[AppError, List[QuarantineEntry]]](Right(List.empty)) { (acc, e) =>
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
    recovered.flatMap { state =>
      if (state != data)
        repository.saveState(c, state).map(saved => state)
      else
        Right(state)
    }
  }

  private def loadNow(): Either[AppError, Session] = for {
    c <- repository.loadConfig()
    data <- repository.loadState(c)
    recovered <- recover(c, data)
  } yield Session(c, recovered, None)


  private def changeRootNow(s: Session, root: SearchRoot, edit: Boolean): Either[AppError, Session] = for {
    checked <- Rules.upsertRoot(s.config, root, edit)
    path <- Safety.root(root, checked)
    normalized = root.copy(path = path.toString)
    c <- Rules.upsertRoot(s.config, normalized, edit)
    saved <- repository.saveConfig(c)
  } yield s.copy(config = c, scan = None)

  private def removeRootNow(s: Session, id: String): Either[AppError, Session] = for {
    c <- Rules.removeRoot(s.config, id)
    saved <- repository.saveConfig(c)
  } yield s.copy(config = c, scan = None)

  private def scanNow(s: Session): Either[AppError, Change] = Scanner.scan(s.config, System.currentTimeMillis()).map { result =>
    val data = record(s.data, "scan", "roots", "Найдено: " + result.snapshot.candidates.size)
    val next = s.copy(scan = Some(result.snapshot), data = data)
    val saveWarnings = save(next).left.toOption.toList
    val warnings = result.warnings ++ saveWarnings
    val completed = result.snapshot.reports.size
    Change(next, warnings, completed)
  }

  def select(s: Session, selection: Selection): Either[AppError, Session] =
    s.scan.toRight(ActionUnavailable)
      .flatMap(snapshot => Rules.select(snapshot, selection))
      .map(snapshot => s.copy(scan = Some(snapshot)))

  private def journal(before: Session, staged: Session, after: Session)(io: => Either[AppError, Unit]): Either[AppError, Change] =
    save(staged).flatMap { stagedSaved =>
      io match {
        case Right(operationDone) =>
          val warnings = save(after).left.toOption.toList
          Right(Change(after, warnings, 1))
        case Left(error) =>
          save(before) match {
            case Right(rollbackSaved) => Left(error)
            case Left(saveError) => Right(Change(staged, List(error, saveError)))
          }
      }
    }

  private def batch(s: Session, ids: List[String])(step: (Session, String) => Either[AppError, Change]): Change =
    ids.foldLeft(Change(s)) { (acc, id) =>
      step(acc.session, id) match {
        case Left(error) => acc.copy(warnings = acc.warnings :+ error)
        case Right(next) =>
          val warnings = acc.warnings ++ next.warnings
          val completed = acc.completed + next.completed
          Change(next.session, warnings, completed)
      }
    }

  private def setEntryStatus(data: AppState, id: String, status: String): AppState = {
    val entries = data.quarantine.map { entry =>
      if (entry.id == id) entry.copy(status = status)
      else entry
    }
    data.copy(quarantine = entries)
  }

  private def removeEntry(data: AppState, id: String): AppState = {
    val entries = data.quarantine.filterNot(entry => entry.id == id)
    data.copy(quarantine = entries)
  }

  private def moveSelectedNow(s: Session): Either[AppError, Change] =
    if (s.selected.isEmpty) Left(NoSelection)
    else Right(batch(s, s.selected.map(candidate => candidate.path)) { (current, path) =>
      for {
        candidate <- current.candidates.find(item => item.path == path).toRight(CandidateNotFound(path))
        entry <- Quarantine.prepare(candidate, current.config, System.currentTimeMillis())
        stagedEntry = entry.copy(status = "moving")
        stagedData = current.data.copy(quarantine = current.data.quarantine :+ stagedEntry)
        staged = current.copy(data = stagedData)
        updatedData = current.data.copy(quarantine = current.data.quarantine :+ entry)
        nextData = record(updatedData, "quarantine", path, entry.id)
        nextScan = current.scan.map { snapshot =>
          val candidates = snapshot.candidates.filterNot(item => item.path == path)
          val selected = snapshot.selected - path
          snapshot.copy(candidates = candidates, selected = selected)
        }
        next = current.copy(data = nextData, scan = nextScan)
        result <- journal(current, staged, next) {
          Safety.quarantinePath(entry, current.config).flatMap(dest => Quarantine.move(Paths.get(path), dest))
        }
      } yield result
    })


  private def restoreNow(s: Session, id: String, target: RestoreTarget): Either[AppError, Change] =
    if (target == RestoreTarget.ReplaceFile)
      replaceRestoreNow(s, id)
    else for {
      entry <- s.data.quarantine.find(item => item.id == id).toRight(EntryNotFound(id))
      paths <- Quarantine.validateRestore(entry, target, s.config)
      (source, dest) = paths
      staged = s.copy(data = setEntryStatus(s.data, id, "restoring"))
      nextData = record(removeEntry(s.data, id), "restore", dest.toString, id)
      next = s.copy(data = nextData, scan = None)
      result <- journal(s, staged, next) {
        Quarantine.move(source, dest)
      }
    } yield result


  private def replaceRestoreNow(s: Session, id: String): Either[AppError, Change] = for {
    entry <- s.data.quarantine.find(item => item.id == id).toRight(EntryNotFound(id))
    paths <- Quarantine.validateRestore(entry, RestoreTarget.ReplaceFile, s.config)
    (source, dest) = paths
    size <- FileSystem.size(dest)
    now = System.currentTimeMillis()
    backupId = UUID.randomUUID().toString
    backup = entry.copy(id = backupId, originalPath = dest.toString,
      quarantinePath = Paths.get(s.config.quarantineDirectory, backupId, dest.getFileName.toString).toString,
      objectType = "file", size = size, movedAt = now, retentionDays = s.config.defaultRetentionDays,
      deleteAfter = now + s.config.defaultRetentionDays.toLong * 86400000L, status = "moving")
    staged = s.copy(data = s.data.copy(quarantine = s.data.quarantine :+ backup))
    afterBackup = staged.copy(data = setEntryStatus(staged.data, backupId, "waiting"))
    backed <- journal(s, staged, afterBackup) {
      Safety.quarantinePath(backup, s.config).flatMap(p => Quarantine.move(dest, p))
    }
    restored <- finishRestore(backed, id)
  } yield restored

  private def finishRestore(backed: Change, id: String): Either[AppError, Change] = {
    if (backed.completed == 0)
      Right(backed)
    else
      restoreNow(backed.session, id, RestoreTarget.Original) match {
        case Left(error) => Right(Change(backed.session, backed.warnings :+ error))
        case Right(restored) =>
          Right(restored.copy(warnings = backed.warnings ++ restored.warnings))
      }
  }

  private def purgeNow(s: Session, ids: List[String]): Either[AppError, Change] =
    if (ids.isEmpty) Left(ActionUnavailable)
    else Right(batch(s, ids.distinct) { (current, id) =>
      for {
        entry <- current.data.quarantine.find(item => item.id == id).toRight(EntryNotFound(id))
        expiryChecked <- Either.cond(entry.deleteAfter <= System.currentTimeMillis(), (), NotExpired(id))
        path <- Safety.quarantinePath(entry, current.config)
        staged = current.copy(data = setEntryStatus(current.data, id, "deleting"))
        nextData = record(removeEntry(current.data, id), "delete", entry.originalPath, id)
        next = current.copy(data = nextData)
        result <- journal(current, staged, next)(FileSystem.deleteTree(path))
      } yield result
    })


  private def extendNow(s: Session, id: String, days: Int): Either[AppError, Session] = for {
    entry <- s.data.quarantine.find(item => item.id == id).toRight(EntryNotFound(id))
    changed <- Rules.extend(entry, days)
    data = record(s.data.copy(quarantine = s.data.quarantine.map(e => if (e.id == id) changed else e)),
      "extend", id, days.toString)
    next = s.copy(data = data)
    saved <- save(next)
  } yield next

  private def saveAllNow(s: Session): Either[AppError, Unit] =
    repository.saveConfig(s.config).flatMap(configSaved => save(s))

  def load(): IO[Either[AppError, Session]] = IO.delay(loadNow())
  def reload(): IO[Either[AppError, Session]] = load()
  def changeRoot(s: Session, root: SearchRoot, edit: Boolean): IO[Either[AppError, Session]] =
    IO.delay(changeRootNow(s, root, edit))
  def removeRoot(s: Session, id: String): IO[Either[AppError, Session]] = IO.delay(removeRootNow(s, id))
  def scan(s: Session): IO[Either[AppError, Change]] = IO.delay(scanNow(s))
  def moveSelected(s: Session): IO[Either[AppError, Change]] = IO.delay(moveSelectedNow(s))
  def restore(s: Session, id: String, target: RestoreTarget): IO[Either[AppError, Change]] =
    IO.delay(restoreNow(s, id, target))
  def purge(s: Session, ids: List[String]): IO[Either[AppError, Change]] = IO.delay(purgeNow(s, ids))
  def extend(s: Session, id: String, days: Int): IO[Either[AppError, Session]] = IO.delay(extendNow(s, id, days))
  def saveAll(s: Session): IO[Either[AppError, Unit]] = IO.delay(saveAllNow(s))
}
