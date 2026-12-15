package cleaner.service

import cleaner.model.{AppError, RestoreTarget, Candidate, QuarantineEntry, AppConfig}
import cleaner.model.AppError.{InvalidInput, MissingPath, UnsafePath, DestinationExists, InsufficientSpace}
import cleaner.storage.FileSystem
import java.nio.file.{Files, Paths, Path, LinkOption, StandardCopyOption}
import java.util.UUID

object Quarantine {
  def prepare(candidate: Candidate, c: AppConfig, now: Long): Either[AppError, QuarantineEntry] = for {
    checked <- Scanner.recheck(candidate, c, now)
    base <- FileSystem.path(c.quarantineDirectory)
    source <- FileSystem.path(checked.path)
  } yield {
    val id = UUID.randomUUID().toString
    val name = source.getFileName.toString
    val quarantinePath = base.resolve(id).resolve(name).toString
    val deleteAfter = now + checked.retentionDays.toLong * 86400000L
    QuarantineEntry(
      id = id,
      originalPath = source.toString,
      quarantinePath = quarantinePath,
      rootId = candidate.rootId, name = name, objectType = checked.objectType,
      size = checked.size, movedAt = now,
      retentionDays = checked.retentionDays,
      deleteAfter = deleteAfter,
      ruleId = checked.ruleId, category = checked.category, status = "waiting"
    )
  }

  def move(source: Path, destination: Path, replace: Boolean = false): Either[AppError, Unit] =
    FileSystem.attempt("перемещение", source.toString) {
      Files.createDirectories(destination.getParent)
      if (replace) Files.move(source, destination, StandardCopyOption.REPLACE_EXISTING)
      else Files.move(source, destination)
      ()
    }

  def destination(entry: QuarantineEntry, target: RestoreTarget): Either[AppError, Path] =
    FileSystem.path(entry.originalPath).flatMap { original => target match {
      case RestoreTarget.Original => Right(original)
      case RestoreTarget.ReplaceFile =>
        Either.cond(Files.isRegularFile(original, LinkOption.NOFOLLOW_LINKS), original, UnsafePath(original.toString))
      case RestoreTarget.Rename(name) =>
        FileSystem.path(name).flatMap { checkedName =>
          if (name.trim.isEmpty || Paths.get(name).getNameCount != 1 || name == "." || name == ".." ||
            Paths.get(name).isAbsolute) Left(InvalidInput("имя", name))
          else Right(original.resolveSibling(name))
        }
      case RestoreTarget.Directory(text) => Safety.directory(text).map(directory => directory.resolve(entry.name))
    }}

  def validateRestore(entry: QuarantineEntry, target: RestoreTarget, c: AppConfig): Either[AppError, (Path, Path)] = for {
    source <- Safety.quarantinePath(entry, c)
    sourceChecked <- Either.cond(Files.exists(source, LinkOption.NOFOLLOW_LINKS), (), MissingPath(source.toString))
    dest <- destination(entry, target)
    destinationChecked <- Either.cond(!Files.exists(dest, LinkOption.NOFOLLOW_LINKS) || target == RestoreTarget.ReplaceFile,
      (), DestinationExists(dest.toString))
    parent <- Option(dest.getParent).toRight(UnsafePath(dest.toString))
    parentChecked <- Safety.directory(parent.toString)
    q <- FileSystem.attempt("путь восстановления", dest.toString) {
      Safety.canonical(Paths.get(c.quarantineDirectory).toAbsolutePath.normalize())
    }
    realParent <- FileSystem.attempt("каталог восстановления", parent.toString)(parent.toRealPath())
    locationChecked <- Either.cond(!realParent.startsWith(q), (), UnsafePath(dest.toString))
    space <- FileSystem.attempt("свободное место", parent.toString)(Files.getFileStore(parent).getUsableSpace)
    spaceChecked <- Either.cond(space >= entry.size, (), InsufficientSpace(parent.toString))
  } yield (source, dest)
}
