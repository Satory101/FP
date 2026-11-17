package cleaner.domain

import cleaner.model._
import cleaner.model.AppError._

object Rules {
  def validate(config: AppConfig): Either[AppError, AppConfig] = {
    val problem =
      if (config.defaultRetentionDays < 0 || config.maximumScanDepth < 0 || config.maximumScanDepth > 256)
        Some("Глубина должна быть от 0 до 256, срок хранения — неотрицательным")
      else if (config.roots.map(_.id).distinct.size != config.roots.size) Some("Повторяются id точек")
      else if (config.rules.map(_.id).distinct.size != config.rules.size) Some("Повторяются id правил")
      else if (config.profiles.map(_.name).distinct.size != config.profiles.size) Some("Повторяются профили")
      else if (!config.profiles.exists(_.name == config.defaultProfile)) Some("Нет профиля по умолчанию")
      else if (config.profiles.exists(p => p.categories.exists(c => !config.rules.exists(_.category == c))))
        Some("Профиль ссылается на неизвестную категорию")
      else if (config.rules.exists(r => r.id.trim.isEmpty || r.retentionDays < 0 || r.minimumAgeHours < 0 ||
        r.minimumAgeHours > Long.MaxValue / 3600000L || !Set("file", "directory")(r.targetType)))
        Some("Некорректное правило")
      else if (config.roots.exists(r => r.id.trim.isEmpty || r.name.trim.isEmpty || r.path.trim.isEmpty ||
        r.maxDepth < 0 || r.maxDepth > config.maximumScanDepth || !config.profiles.exists(_.name == r.profile)))
        Some("Некорректная точка поиска")
      else None
    problem.toLeft(config).left.map(InvalidConfig)
  }

  def upsertRoot(config: AppConfig, root: SearchRoot, edit: Boolean): Either[AppError, AppConfig] = {
    val exists = config.roots.exists(_.id == root.id)
    if (edit && !exists) Left(RootNotFound(root.id))
    else if (!edit && exists) Left(DuplicateRoot(root.id))
    else if (!config.profiles.exists(_.name == root.profile)) Left(ProfileNotFound(root.profile))
    else validate(config.copy(roots =
      if (edit) config.roots.map(r => if (r.id == root.id) root else r) else config.roots :+ root))
  }

  def removeRoot(config: AppConfig, id: String): Either[AppError, AppConfig] =
    config.roots.find(_.id == id).toRight(RootNotFound(id))
      .map(_ => config.copy(roots = config.roots.filterNot(_.id == id)))

  def select(scan: ScanSnapshot, selection: Selection): Either[AppError, ScanSnapshot] = {
    val chosen = selection match {
      case Selection.All => Right(scan.candidates.map(_.path).toSet)
      case Selection.One(path) => scan.candidates.find(_.path == path).toRight(CandidateNotFound(path))
        .map(c => if (scan.selected(c.path)) scan.selected - c.path else scan.selected + c.path)
      case Selection.Category(name) => Right(scan.candidates.filter(_.category == name).map(_.path).toSet)
      case Selection.Rule(id) => Right(scan.candidates.filter(_.ruleId == id).map(_.path).toSet)
    }
    chosen.map(paths => scan.copy(selected = paths))
  }

  def expired(entries: List[QuarantineEntry], now: Long): List[QuarantineEntry] =
    entries.filter(_.deleteAfter <= now)

  def extend(entry: QuarantineEntry, days: Int): Either[AppError, QuarantineEntry] =
    if (days <= 0 || entry.retentionDays.toLong + days > Int.MaxValue ||
      entry.deleteAfter > Long.MaxValue - days.toLong * 86400000L) Left(InvalidInput("дни", days.toString))
    else Right(entry.copy(retentionDays = entry.retentionDays + days,
      deleteAfter = entry.deleteAfter + days.toLong * 86400000L))

  def deduplicate(candidates: List[Candidate]): List[Candidate] = {
    val unique = candidates.distinctBy(_.path).sortBy(c => (c.path.length, c.path))
    // A selected build directory already includes every candidate below it.
    unique.foldLeft(List.empty[Candidate]) { (kept, next) =>
      if (kept.exists(c => c.objectType == "directory" &&
        java.nio.file.Paths.get(next.path).startsWith(java.nio.file.Paths.get(c.path)))) kept
      else kept :+ next
    }
  }
}
