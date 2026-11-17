package cleaner.storage

import cleaner.model._
import cleaner.model.AppError._
import java.nio.file._
import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters._
import scala.util.Try

object FileSystem {
  def attempt[A](operation: String, path: String)(body: => A): Either[AppError, A] =
    Try(body).toEither.left.map {
      case _: NoSuchFileException => MissingPath(path)
      case _: AccessDeniedException => AccessDenied(path)
      case _: FileAlreadyExistsException => DestinationExists(path)
      case ex => IoFailure(operation, path, Option(ex.getMessage).getOrElse(ex.getClass.getSimpleName))
    }

  def path(text: String): Either[AppError, Path] =
    if (text.trim.isEmpty) Left(InvalidInput("путь", text))
    else attempt("разбор пути", text)(Paths.get(text).toAbsolutePath.normalize())

  def read(path: Path): Either[AppError, Option[List[String]]] = attempt("чтение", path.toString) {
    if (Files.notExists(path)) None else Some(Files.readAllLines(path, UTF_8).asScala.toList)
  }

  def write(path: Path, lines: List[String]): Either[AppError, Unit] = attempt("запись", path.toString) {
    val absolute = path.toAbsolutePath.normalize()
    val parent = absolute.getParent
    Files.createDirectories(parent)
    val temp = Files.createTempFile(parent, "cleaner-", ".tmp")
    try {
      Files.write(temp, lines.asJava, UTF_8)
      try Files.move(temp, absolute, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      catch { case _: AtomicMoveNotSupportedException =>
        Files.move(temp, absolute, StandardCopyOption.REPLACE_EXISTING)
      }
      ()
    } finally Files.deleteIfExists(temp)
  }

  def log(pathText: String, message: String): Either[AppError, Unit] = path(pathText).flatMap { p =>
    attempt("журнал", pathText) {
      Files.createDirectories(p.getParent)
      Files.write(p, (java.time.Instant.now().toString + " " + message + "\n").getBytes(UTF_8),
        StandardOpenOption.CREATE, StandardOpenOption.APPEND)
      ()
    }
  }

  def size(path: Path): Either[AppError, Long] = attempt("размер", path.toString) {
    if (!Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS)) Files.size(path)
    else {
      val stream = Files.walk(path)
      try stream.iterator().asScala.filter(p => Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS))
        .map(Files.size(_)).sum
      finally stream.close()
    }
  }

  def deleteTree(path: Path): Either[AppError, Unit] = attempt("удаление", path.toString) {
    if (Files.exists(path, LinkOption.NOFOLLOW_LINKS)) {
      val stream = Files.walk(path)
      try stream.iterator().asScala.toList.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
    }
  }
}
