package cleaner.service

import cleaner.model.{AppError, SearchRoot, CleanupRule, Candidate, ScanReport, AppConfig, ScanSnapshot}
import cleaner.model.AppError.{RootNotFound, RuleNotFound, ObjectChanged, IoFailure, NoEnabledRoots}
import cleaner.domain.Rules
import cleaner.storage.FileSystem
import java.nio.file.{Files, Paths, Path, FileVisitOption, FileVisitResult, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.io.IOException
import java.util.EnumSet
import scala.collection.mutable.ListBuffer
import scala.jdk.javaapi.CollectionConverters

case class ScanResult(snapshot: ScanSnapshot, warnings: List[AppError])

object Scanner {
  private val markers = List("build.sbt", "pom.xml", "build.gradle", "build.gradle.kts", "package.json")

  def projectMarker(path: Path): Either[AppError, Boolean] = FileSystem.attempt("маркеры проекта", path.toString) {
    Option(path.getParent).exists { parent =>
      markers.exists(m => Files.exists(parent.resolve(m))) || {
        val stream = Files.list(parent)
        try CollectionConverters.asScala(stream.iterator()).exists { p =>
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
      try CollectionConverters.asScala(stream.iterator()).exists(item => Safety.excluded(item, root))
      finally stream.close()
    }

  private def matchesType(path: Path, rule: CleanupRule): Boolean =
    if (rule.targetType == "file") Files.isRegularFile(path)
    else Files.isDirectory(path)

  private def matchesName(name: String, rule: CleanupRule): Boolean =
    rule.extensions.exists(extension => name.endsWith(extension.toLowerCase(java.util.Locale.ROOT))) ||
      rule.exactNames.exists(exactName => exactName.equalsIgnoreCase(name))

  def matching(path: Path, root: SearchRoot, c: AppConfig, now: Long): Either[AppError, Option[CleanupRule]] = {
    val profile = c.profiles.find(profile => profile.name == root.profile)
    val categories = profile.map(profile => profile.categories).getOrElse(List.empty)
    FileSystem.attempt("атрибуты", path.toString) {
      val name = path.getFileName.toString.toLowerCase(java.util.Locale.ROOT)
      val modified = Files.getLastModifiedTime(path).toMillis
      val matchingRules = c.rules.filter { rule =>
        rule.enabled && categories.contains(rule.category) &&
          matchesType(path, rule) &&
          (rule.minimumAgeHours == 0 || now - modified >= rule.minimumAgeHours * 3600000L) &&
          matchesName(name, rule)
      }
      matchingRules.sortBy(rule => -rule.priority.toLong)
    }.flatMap { rules =>
      rules.foldLeft[Either[AppError, Option[CleanupRule]]](Right(None)) { (result, rule) =>
        result.flatMap {
          case Some(foundRule) => Right(Some(foundRule))
          case None => checkRule(path, root, rule)
        }
      }
    }
  }

  private def checkRule(path: Path, root: SearchRoot, rule: CleanupRule): Either[AppError, Option[CleanupRule]] = {
    if (rule.targetType != "directory")
      Right(Some(rule))
    else if (rule.category == "build-output")
      projectMarker(path).flatMap { hasMarker =>
        if (hasMarker) checkExclusions(path, root, rule)
        else Right(None)
      }
    else
      checkExclusions(path, root, rule)
  }

  private def checkExclusions(path: Path, root: SearchRoot, rule: CleanupRule): Either[AppError, Option[CleanupRule]] =
    containsExcluded(path, root).map { blocked =>
      if (blocked) None
      else Some(rule)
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
              case Some(rule) => describe(real, actualRoot, rule).map(candidate => Some(candidate))
            }
          } match {
            case Right(Some(candidate)) =>
              found += candidate
              true
            case Right(None) => false
            case Left(error) =>
              warnings += error
              true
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
      walked.map { walkFinished =>
        val report = ScanReport(root.id, root.path, root.profile, checked, found.toList, warnings.size)
        (report, warnings.toList)
      }
    }

  def scan(c: AppConfig, now: Long): Either[AppError, ScanResult] = {
    val enabled = c.roots.filter(root => root.enabled)
    if (enabled.isEmpty) Left(NoEnabledRoots)
    else {
      val results = enabled.map(root => scanRoot(root, c, now))
      val reports = results.flatMap {
        case Right((report, warnings)) => List(report)
        case Left(error) => List.empty
      }
      val errors = results.flatMap {
        case Right((report, warnings)) => warnings
        case Left(error) => List(error)
      }
      val allCandidates = reports.flatMap(report => report.candidates)
      val uniqueCandidates = Rules.deduplicate(allCandidates)
      val snapshot = ScanSnapshot(uniqueCandidates, Set.empty, reports)
      Right(ScanResult(snapshot, errors))
    }
  }

  def recheck(candidate: Candidate, c: AppConfig, now: Long): Either[AppError, Candidate] = for {
    root <- c.roots.find(r => r.id == candidate.rootId && r.enabled).toRight(RootNotFound(candidate.rootId))
    path <- FileSystem.path(candidate.path)
    real <- Safety.candidate(path, root, c)
    size <- FileSystem.size(real)
    modified <- FileSystem.attempt("дата изменения", real.toString)(Files.getLastModifiedTime(real).toMillis)
    attributesChecked <- Either.cond(size == candidate.size && modified == candidate.lastModified,
      (), ObjectChanged(candidate.path))
    rule <- matching(real, root, c, now).flatMap(rule => rule.toRight(RuleNotFound(candidate.ruleId)))
    base <- Safety.root(root, c)
    current <- describe(real, root.copy(path = base.toString), rule)
    candidateChecked <- Either.cond(current.size == candidate.size && current.lastModified == candidate.lastModified &&
      current.ruleId == candidate.ruleId && current.objectType == candidate.objectType,
      (), ObjectChanged(candidate.path))
  } yield current
}
