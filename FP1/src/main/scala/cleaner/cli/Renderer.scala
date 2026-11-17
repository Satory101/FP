package cleaner.cli

import cleaner.model._
import cleaner.model.AppError._
import java.time.{Instant, ZoneId}
import java.time.format.DateTimeFormatter

object Renderer {
  def size(bytes: Long): String = {
    val units = Vector("Б", "КБ", "МБ", "ГБ", "ТБ")
    val index = if (bytes <= 0) 0 else math.min(4, (math.log(bytes.toDouble) / math.log(1024)).toInt)
    f"${bytes / math.pow(1024, index)}%.2f ${units(index)}"
  }
  def date(millis: Long): String = DateTimeFormatter.ofPattern("dd.MM.yyyy HH:mm:ss")
    .withZone(ZoneId.systemDefault()).format(Instant.ofEpochMilli(millis))
  def error(e: AppError): String = e match {
    case InvalidInput(field, value) => s"Неверный ввод ($field): '$value'"
    case UnknownChoice(value) => s"Нет доступного пункта '$value'"
    case MissingPath(path) => s"Путь не найден: $path"
    case NotDirectory(path) => s"Это не каталог: $path"
    case AccessDenied(path) => s"Нет доступа: $path"
    case UnsafePath(path) => s"Защищённый или небезопасный путь: $path"
    case DuplicateRoot(id) => s"Точка с id '$id' уже существует"
    case RootNotFound(id) => s"Точка '$id' не найдена или выключена"
    case ProfileNotFound(name) => s"Профиль '$name' не найден"
    case RuleNotFound(id) => s"Правило '$id' больше не подходит объекту"
    case CandidateNotFound(path) => s"Нет кандидата: $path"
    case EntryNotFound(id) => s"Запись карантина '$id' не найдена"
    case ObjectChanged(path) => s"Объект изменился после сканирования: $path. Выполните сканирование заново"
    case DestinationExists(path) => s"Путь уже занят: $path"
    case NotExpired(id) => s"Срок хранения '$id' ещё не истёк"
    case InsufficientSpace(path) => s"Недостаточно места: $path"
    case InvalidConfig(reason) => s"Некорректная конфигурация: $reason"
    case CorruptData(file, line, reason) => s"Повреждён файл $file, строка $line: $reason"
    case IoFailure(operation, path, detail) => s"Не удалось выполнить '$operation': $path ($detail)"
    case RollbackFailed(original, rollback) => error(original) + "; откат: " + error(rollback)
    case NoEnabledRoots => "Нет включённых точек поиска"
    case NoSelection => "Нет выбранных объектов"
    case ActionUnavailable => "Действие недоступно в текущем состоянии"
  }
  def roots(s: Session): List[String] = s.config.roots.map { r =>
    s"${r.id}: ${r.name} | ${r.path} | ${r.profile} | глубина ${r.maxDepth} | " +
      (if (r.enabled) "включена" else "выключена") + s" | исключения: ${r.exclusions.mkString(", ")}"
  }
  def candidates(items: List[Candidate], selected: Set[String]): List[String] =
    if (items.isEmpty) List("Кандидаты не найдены") else items.zipWithIndex.map { case (c, i) =>
      s"${i + 1}. ${if (selected(c.path)) "[x]" else "[ ]"} ${c.path} | ${size(c.size)} | " +
        s"${c.category} | ${c.ruleId}: ${c.reason} | изменён ${date(c.lastModified)} | хранить ${c.retentionDays} дн."
    }
  def plan(items: List[Candidate]): List[String] =
    List(s"План: ${items.size} объектов, ${size(items.map(_.size).sum)}") ++
      items.map(c => s"${c.path} → карантин, ${c.retentionDays} дн.")
  def quarantine(items: List[QuarantineEntry]): List[String] =
    if (items.isEmpty) List("Карантин пуст") else items.map(e =>
      s"${e.id}: ${e.originalPath} | ${size(e.size)} | до ${date(e.deleteAfter)} | ${e.status}\n  ${e.quarantinePath}")
  def history(items: List[HistoryEntry]): List[String] = items.map(e =>
    s"${date(e.timestamp)} | ${e.operation} | ${e.target} | ${e.status} | ${e.details}")
  def rules(c: AppConfig): List[String] = c.profiles.map(p => s"Профиль ${p.name}: ${p.categories.mkString(", ")}") ++
    c.rules.map(r => s"${r.id}: ${r.description} | ${r.category} | ${r.targetType} | " +
      s"${(r.extensions ++ r.exactNames).mkString(", ")} | возраст от ${r.minimumAgeHours} ч. | " +
      s"хранить ${r.retentionDays} дн. | приоритет ${r.priority} | включено: ${r.enabled}")
  def scanReport(scan: ScanSnapshot): List[String] = {
    List("Отчёт сканирования") ++ scan.reports.flatMap(r =>
      List(s"${r.rootPath} (${r.profile}): проверено ${r.checkedCount}, найдено ${r.candidates.size}, ошибок ${r.errorCount}") ++
        candidates(r.candidates, Set.empty)) ++
      List(s"После устранения пересечений: ${scan.candidates.size} объектов, ${size(scan.candidates.map(_.size).sum)}") ++
      scan.candidates.groupBy(_.category).toList.sortBy(_._1).map { case (cat, xs) =>
        s"$cat: ${xs.size}, ${size(xs.map(_.size).sum)}"
      }
  }
  def quarantineReport(items: List[QuarantineEntry]): List[String] =
    List(s"Карантин: ${items.size} объектов, ${size(items.map(_.size).sum)}",
      s"Просрочено: ${items.count(_.deleteAfter <= System.currentTimeMillis())}") ++
      items.groupBy(_.category).toList.sortBy(_._1).map { case (k, xs) => s"$k: ${xs.size}, ${size(xs.map(_.size).sum)}" }
  def historyReport(items: List[HistoryEntry]): List[String] =
    List("Операций: " + items.size) ++ items.groupBy(_.operation).toList.sortBy(_._1).map {
      case (operation, xs) => operation + ": " + xs.size
    }
}
