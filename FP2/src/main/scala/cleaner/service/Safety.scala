package cleaner.service

import cleaner.model.{AppError, SearchRoot, QuarantineEntry, AppConfig}
import cleaner.model.AppError.{MissingPath, NotDirectory, AccessDenied, UnsafePath}
import cleaner.storage.FileSystem
import java.nio.file.{Files, Paths, Path}

object Safety {
  def directory(text: String): Either[AppError, Path] = FileSystem.path(text).flatMap { p =>
    if (!Files.exists(p)) Left(MissingPath(text))
    else if (!Files.isDirectory(p)) Left(NotDirectory(text))
    else if (!Files.isReadable(p)) Left(AccessDenied(text))
    else FileSystem.attempt("реальный путь", text)(p.toRealPath())
  }

  def canonical(path: Path): Path =
    if (Files.exists(path)) path.toRealPath()
    else Option(path.getParent).map(p => canonical(p).resolve(path.getFileName)).getOrElse(path)

  def root(root: SearchRoot, c: AppConfig): Either[AppError, Path] = directory(root.path).flatMap { p =>
    FileSystem.attempt("проверка точки", p.toString) {
      val quarantine = canonical(Paths.get(c.quarantineDirectory).toAbsolutePath.normalize())
      val home = Paths.get(System.getProperty("user.home")).toRealPath()
      val isProtected = p == p.getRoot || p == home
      val overlapsQuarantine = quarantine.startsWith(p) || p.startsWith(quarantine)
      !isProtected && !overlapsQuarantine
    }.flatMap(ok => Either.cond(ok, p, UnsafePath(p.toString)))
  }

  def excluded(path: Path, root: SearchRoot): Boolean = {
    val text = path.toAbsolutePath.normalize().toString.toLowerCase(java.util.Locale.ROOT)
    root.exclusions.exists(e => text.contains(e.toLowerCase(java.util.Locale.ROOT)))
  }

  def candidate(path: Path, root: SearchRoot, c: AppConfig): Either[AppError, Path] = for {
    base <- Safety.root(root, c)
    real <- FileSystem.attempt("проверка пути", path.toString)(path.toRealPath())
    q <- FileSystem.attempt("проверка карантина", c.quarantineDirectory) {
      canonical(Paths.get(c.quarantineDirectory).toAbsolutePath.normalize())
    }
    pathChecked <- Either.cond(real != base && real.startsWith(base) && !real.startsWith(q) &&
      !q.startsWith(real) && !excluded(path, root) && !excluded(real, root), (), UnsafePath(path.toString))
  } yield real

  def quarantinePath(entry: QuarantineEntry, c: AppConfig): Either[AppError, Path] = for {
    q <- FileSystem.path(c.quarantineDirectory)
    p <- FileSystem.path(entry.quarantinePath)
    safe <- FileSystem.attempt("проверка карантина", p.toString) {
      val base = canonical(q)
      val parent = canonical(p.getParent)
      parent.startsWith(base) && parent != base && p.startsWith(q) && p.getNameCount == q.getNameCount + 2 &&
        p.getFileName.toString == entry.name && p.getParent.getFileName.toString == entry.id &&
        !Files.isSymbolicLink(p) && !Files.isSymbolicLink(p.getParent)
    }
    pathChecked <- Either.cond(safe, (), UnsafePath(p.toString))
  } yield p
}
