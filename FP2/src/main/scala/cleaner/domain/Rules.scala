package cleaner.domain

import cleaner.model.{AppError, Selection, SearchRoot, Candidate, QuarantineEntry, AppConfig, ScanSnapshot}
import cleaner.model.AppError.{InvalidInput, DuplicateRoot, RootNotFound, ProfileNotFound, CandidateNotFound, InvalidConfig}

object Rules {
  def validate(config: AppConfig): Either[AppError, AppConfig] = {
    val problem =
      if (config.defaultRetentionDays < 0 || config.maximumScanDepth < 0 || config.maximumScanDepth > 256)
        Some("Глубина должна быть от 0 до 256, срок хранения — неотрицательным")
      else if (config.roots.map(root => root.id).distinct.size != config.roots.size) Some("Повторяются id точек")
      else if (config.rules.map(rule => rule.id).distinct.size != config.rules.size) Some("Повторяются id правил")
      else if (config.profiles.map(profile => profile.name).distinct.size != config.profiles.size) Some("Повторяются профили")
      else if (!config.profiles.exists(profile => profile.name == config.defaultProfile)) Some("Нет профиля по умолчанию")
      else if (config.profiles.exists(p => p.categories.exists(c => !config.rules.exists(rule => rule.category == c))))
        Some("Профиль ссылается на неизвестную категорию")
      else if (config.rules.exists(r => r.id.trim.isEmpty || r.retentionDays < 0 || r.minimumAgeHours < 0 ||
        r.minimumAgeHours > Long.MaxValue / 3600000L || !Set("file", "directory")(r.targetType)))
        Some("Некорректное правило")
      else if (config.roots.exists(r => r.id.trim.isEmpty || r.name.trim.isEmpty || r.path.trim.isEmpty ||
        r.maxDepth < 0 || r.maxDepth > config.maximumScanDepth || !config.profiles.exists(profile => profile.name == r.profile)))
        Some("Некорректная точка поиска")
      else None
    problem match {
      case Some(reason) => Left(InvalidConfig(reason))
      case None => Right(config)
    }
  }

  def upsertRoot(config: AppConfig, root: SearchRoot, edit: Boolean): Either[AppError, AppConfig] = {
    val exists = config.roots.exists(item => item.id == root.id)
    if (edit && !exists) Left(RootNotFound(root.id))
    else if (!edit && exists) Left(DuplicateRoot(root.id))
    else if (!config.profiles.exists(profile => profile.name == root.profile)) Left(ProfileNotFound(root.profile))
    else {
      val roots =
        if (edit) config.roots.map(existing => if (existing.id == root.id) root else existing)
        else config.roots :+ root
      val updated = config.copy(roots = roots)
      validate(updated)
    }
  }

  def removeRoot(config: AppConfig, id: String): Either[AppError, AppConfig] =
    config.roots.find(root => root.id == id).toRight(RootNotFound(id))
      .map(found => config.copy(roots = config.roots.filterNot(root => root.id == id)))

  def select(scan: ScanSnapshot, selection: Selection): Either[AppError, ScanSnapshot] = {
    val chosen = selection match {
      case Selection.All => Right(scan.candidates.map(candidate => candidate.path).toSet)
      case Selection.One(path) => scan.candidates.find(candidate => candidate.path == path).toRight(CandidateNotFound(path))
        .map { candidate =>
          if (scan.selected(candidate.path)) scan.selected - candidate.path
          else scan.selected + candidate.path
        }
      case Selection.Category(name) => Right(scan.candidates.filter(candidate => candidate.category == name).map(candidate => candidate.path).toSet)
      case Selection.Rule(id) => Right(scan.candidates.filter(candidate => candidate.ruleId == id).map(candidate => candidate.path).toSet)
    }
    chosen.map(paths => scan.copy(selected = paths))
  }

  def expired(entries: List[QuarantineEntry], now: Long): List[QuarantineEntry] =
    entries.filter(entry => entry.deleteAfter <= now)

  def extend(entry: QuarantineEntry, days: Int): Either[AppError, QuarantineEntry] =
    if (days <= 0 || entry.retentionDays.toLong + days > Int.MaxValue ||
      entry.deleteAfter > Long.MaxValue - days.toLong * 86400000L) Left(InvalidInput("дни", days.toString))
    else Right(entry.copy(retentionDays = entry.retentionDays + days,
      deleteAfter = entry.deleteAfter + days.toLong * 86400000L))

  def deduplicate(candidates: List[Candidate]): List[Candidate] = {
    val unique = candidates.distinctBy(candidate => candidate.path)
    val sorted = unique.sortBy(candidate => (candidate.path.length, candidate.path))
    sorted.foldLeft(List.empty[Candidate]) { (kept, next) =>
      val insideKeptDirectory = kept.exists { candidate =>
        candidate.objectType == "directory" &&
          java.nio.file.Paths.get(next.path).startsWith(java.nio.file.Paths.get(candidate.path))
      }
      if (insideKeptDirectory) kept
      else kept :+ next
    }
  }
}
