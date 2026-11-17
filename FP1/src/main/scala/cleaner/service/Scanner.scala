package cleaner.service

import cleaner.model._
import cleaner.model.AppError._
import cleaner.domain.Rules
import cleaner.storage.FileSystem
import java.nio.file._
import java.nio.file.attribute.BasicFileAttributes
import java.io.IOException
import java.util.EnumSet
import scala.collection.mutable.ListBuffer
import scala.jdk.CollectionConverters._

case class ScanResult(snapshot: ScanSnapshot, warnings: List[AppError])

object Scanner {
  private val markers = List("build.sbt", "pom.xml", "build.gradle", "build.gradle.kts", "package.json")

  def projectMarker(path: Path): Either[AppError, Boolean] = FileSystem.attempt("маркеры проекта", path.toString) {
    Option(path.getParent).exists { parent =>
      markers.exists(m => Files.exists(parent.resolve(m))) || {
        val stream = Files.list(parent)
        try stream.iterator().asScala.exists { p =>
          val name = p.getFileName.toString.toLowerCase(java.util.Locale.ROOT)
          name.endsWith(".csproj") || name.endsWith(".fsproj")
        } finally stream.close()
      }
    }
  }

  private def containsExcluded(path: Path, root: SearchRoot): Either[AppError, Boolean] =
    if (root.exclusions.isEmpty) Right(false)
    else FileSystem.attempt("проверка исключений", path.toString) {
      val stream = Files.walk(path)
      try stream.iterator().asScala.exists(Safety.excluded(_, root))
      finally stream.close()
    }

  def matching(path: Path, root: SearchRoot, c: AppConfig, now: Long): Either[AppError, Option[CleanupRule]] = {
    val categories = c.profiles.find(_.name == root.profile).map(_.categories).getOrElse(Nil)
    FileSystem.attempt("атрибуты", path.toString) {
      val name = path.getFileName.toString.toLowerCase(java.util.Locale.ROOT)
      val modified = Files.getLastModifiedTime(path).toMillis
      c.rules.filter { r =>
        r.enabled && categories.contains(r.category) &&
          (if (r.targetType == "file") Files.isRegularFile(path) else Files.isDirectory(path)) &&
          (r.minimumAgeHours == 0 || now - modified >= r.minimumAgeHours * 3600000L) &&
          (r.extensions.exists(e => name.endsWith(e.toLowerCase(java.util.Locale.ROOT))) ||
            r.exactNames.exists(_.equalsIgnoreCase(name)))
      }.sortBy(r => -r.priority.toLong)
    }.flatMap { rules =>
      rules.foldLeft[Either[AppError, Option[CleanupRule]]](Right(None)) { (acc, rule) =>
        acc.flatMap {
          case some @ Some(_) => Right(some)
          case None if rule.category == "build-output" && rule.targetType == "directory" =>
            projectMarker(path).flatMap {
              case false => Right(None)
              case true => containsExcluded(path, root).map(blocked => Option.when(!blocked)(rule))
            }
          case None if rule.targetType == "directory" =>
            containsExcluded(path, root).map(blocked => Option.when(!blocked)(rule))
          case None => Right(Some(rule))
        }
      }
    }
  }

  def describe(path: Path, root: SearchRoot, rule: CleanupRule): Either[AppError, Candidate] = for {
    size <- FileSystem.size(path)
    modified <- FileSystem.attempt("дата изменения", path.toString)(Files.getLastModifiedTime(path).toMillis)
  } yield Candidate(root.id, path.toString, Paths.get(root.path).toAbsolutePath.normalize().relativize(path).toString,
    rule.targetType, size, rule.category, rule.id, rule.description, rule.retentionDays, modified)

  private def scanRoot(root: SearchRoot, c: AppConfig, now: Long): Either[AppError, (ScanReport, List[AppError])] =
    Safety.root(root, c).flatMap { base =>
      val found = ListBuffer.empty[Candidate]
      val warnings = ListBuffer.empty[AppError]
      var checked = 0
      val walked = FileSystem.attempt("сканирование", base.toString) {
        val options = if (c.followSymbolicLinks) EnumSet.of(FileVisitOption.FOLLOW_LINKS)
          else EnumSet.noneOf(classOf[FileVisitOption])
        val actualRoot = root.copy(path = base.toString)
        def visit(p: Path): Boolean = {
          checked += 1
          if (p == base) false
          else if (Safety.excluded(p, actualRoot)) true
          else Safety.candidate(p, actualRoot, c).flatMap { real =>
            if (Files.isSymbolicLink(p) && !c.followSymbolicLinks) Right(None)
            else matching(real, actualRoot, c, now).flatMap {
              case None => Right(None)
              case Some(rule) => describe(real, actualRoot, rule).map(Some(_))
            }
          } match {
            case Right(Some(candidate)) => found += candidate; true
            case Right(None) => false
            case Left(error) => warnings += error; true
          }
        }
        Files.walkFileTree(base, options, root.maxDepth, new SimpleFileVisitor[Path] {
          override def preVisitDirectory(p: Path, a: BasicFileAttributes): FileVisitResult =
            if (visit(p)) FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
          override def visitFile(p: Path, a: BasicFileAttributes): FileVisitResult = {
            if (!Files.isSymbolicLink(p) || c.followSymbolicLinks) visit(p)
            FileVisitResult.CONTINUE
          }
          override def visitFileFailed(p: Path, ex: IOException): FileVisitResult = {
            warnings += IoFailure("сканирование", p.toString, Option(ex.getMessage).getOrElse("IO"))
            FileVisitResult.CONTINUE
          }
        })
      }
      walked.map(_ => (ScanReport(root.id, root.path, root.profile, checked, found.toList, warnings.size), warnings.toList))
    }

  def scan(c: AppConfig, now: Long): Either[AppError, ScanResult] = {
    val enabled = c.roots.filter(_.enabled)
    if (enabled.isEmpty) Left(NoEnabledRoots)
    else {
      val results = enabled.map(scanRoot(_, c, now))
      val reports = results.flatMap(_.toOption.map(_._1))
      val errors = results.flatMap(_.fold(e => List(e), _._2))
      val snapshot = ScanSnapshot(Rules.deduplicate(reports.flatMap(_.candidates)), Set.empty, reports)
      Right(ScanResult(snapshot, errors))
    }
  }

  def recheck(candidate: Candidate, c: AppConfig, now: Long): Either[AppError, Candidate] = for {
    root <- c.roots.find(r => r.id == candidate.rootId && r.enabled).toRight(RootNotFound(candidate.rootId))
    path <- FileSystem.path(candidate.path)
    real <- Safety.candidate(path, root, c)
    size <- FileSystem.size(real)
    modified <- FileSystem.attempt("дата изменения", real.toString)(Files.getLastModifiedTime(real).toMillis)
    _ <- Either.cond(size == candidate.size && modified == candidate.lastModified,
      (), ObjectChanged(candidate.path))
    rule <- matching(real, root, c, now).flatMap(_.toRight(RuleNotFound(candidate.ruleId)))
    base <- Safety.root(root, c)
    current <- describe(real, root.copy(path = base.toString), rule)
    _ <- Either.cond(current.size == candidate.size && current.lastModified == candidate.lastModified &&
      current.ruleId == candidate.ruleId && current.objectType == candidate.objectType,
      (), ObjectChanged(candidate.path))
  } yield current
}
