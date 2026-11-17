package cleaner.cli

import cleaner.model._
import cleaner.model.Command._
import cleaner.model.AppError._
import cleaner.domain.Rules
import cleaner.service.Safety
import java.nio.file.{Files, Paths, LinkOption}

case class MenuItem(label: String, prepare: () => Either[AppError, Option[Command]])

class Menu(dialog: Dialog, console: Console) {
  private sealed trait ConflictChoice
  private case object RenameChoice extends ConflictChoice
  private case object DirectoryChoice extends ConflictChoice
  private case object ReplaceChoice extends ConflictChoice
  private def item(label: String, command: Command): MenuItem = MenuItem(label, () => Right(Some(command)))
  private def when(condition: Boolean)(items: MenuItem*): List[MenuItem] = if (condition) items.toList else Nil
  private def roots(s: Session) = s.config.roots.map(r => s"${r.id}: ${r.name}" -> r)
  private def entries(s: Session) = s.data.quarantine.map(e => s"${e.id}: ${e.originalPath}" -> e)
  private def activeFile(e: QuarantineEntry): Boolean =
    scala.util.Try(Files.exists(Paths.get(e.quarantinePath), LinkOption.NOFOLLOW_LINKS)).getOrElse(false)

  def items(page: Page, s: Session): List[MenuItem] = {
    val canScan = s.config.roots.exists(r => r.enabled && Safety.root(r, s.config).isRight)
    page match {
    case Page.Main =>
      List(item("Точки поиска", Open(Page.Roots))) ++
      when(canScan)(item("Сканирование", Open(Page.Scan))) ++
      when(s.selected.nonEmpty || s.data.quarantine.nonEmpty)(item("Карантин", Open(Page.Quarantine))) ++
      when(s.data.history.nonEmpty)(item("История", ShowHistory)) ++
      when(s.scan.nonEmpty || s.data.quarantine.nonEmpty || s.data.history.nonEmpty)(item("Отчёты", Open(Page.Reports))) ++
      List(item("Правила и профили", ShowRules), item("Перезагрузить config", Reload))
    case Page.Roots =>
      when(s.config.roots.nonEmpty)(item("Показать точки", ListRoots)) ++
      when(s.config.profiles.nonEmpty)(MenuItem("Добавить точку", () => dialog.root(s, None).map(_.map(AddRoot)))) ++
      when(s.config.roots.nonEmpty)(
        MenuItem("Изменить точку", () => dialog.andThen(dialog.choose("Точка", roots(s)))(r =>
          dialog.root(s, Some(r)).map(_.map(EditRoot)))),
        MenuItem("Удалить точку", () => dialog.andThen(dialog.choose("Точка", roots(s)))(r =>
          dialog.confirm("Удалить точку " + r.name + "? Файлы останутся на месте.", RemoveRoot(r.id)))))
    case Page.Scan =>
      when(canScan)(item("Начать сканирование", StartScan)) ++
      when(s.scan.nonEmpty)(item("Показать результаты", ListCandidates)) ++
      when(s.candidates.nonEmpty)(MenuItem("Выбрать / снять выбор объекта", () =>
        dialog.choose("Объект", s.candidates.map(c => c.relativePath -> c.path)).map(_.map(p => Select(Selection.One(p)))))) ++
      when(s.candidates.exists(c => !s.selected.exists(_.path == c.path)))(item("Выбрать все", Select(Selection.All))) ++
      when(s.candidates.nonEmpty)(
        MenuItem("Выбрать по категории", () => dialog.choose("Категория", s.candidates.map(_.category).distinct.sorted.map(x => x -> x))
          .map(_.map(x => Select(Selection.Category(x))))),
        MenuItem("Выбрать по правилу", () => dialog.choose("Правило", s.candidates.map(_.ruleId).distinct.sorted.map(x => x -> x))
          .map(_.map(x => Select(Selection.Rule(x)))))) ++
      when(s.selected.nonEmpty)(item("Показать выбранные", ListSelected), item("Показать план", ShowPlan),
        item("Переместить выбранные в карантин", MoveSelected), item("Сбросить выбор", ClearSelection))
    case Page.Quarantine =>
      when(s.selected.nonEmpty)(item("Добавить выбранные в карантин", MoveSelected)) ++
      when(s.data.quarantine.nonEmpty)(item("Показать карантин", ListQuarantine)) ++
      when(s.data.quarantine.exists(activeFile))(MenuItem("Восстановить", () =>
        dialog.andThen(dialog.choose("Объект", entries(s).filter(x => activeFile(x._2)))) { e =>
          val original = scala.util.Try(Paths.get(e.originalPath)).toOption
          val occupied = original.exists(p => Files.exists(p, LinkOption.NOFOLLOW_LINKS))
          if (!occupied) Right(Some(Restore(e.id, RestoreTarget.Original)))
          else {
            val choices: List[(String, ConflictChoice)] = List("Другое имя" -> RenameChoice,
              "Другой каталог" -> DirectoryChoice) ++
              Option.when(original.exists(p => Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS)))(
                "Заменить файл (текущий файл сохранится в карантине)" -> ReplaceChoice)
            dialog.andThen(dialog.choose("Исходный путь занят", choices)) {
              case RenameChoice => dialog.text("Новое имя: ").map(_.map(n => Restore(e.id, RestoreTarget.Rename(n))))
              case DirectoryChoice => dialog.text("Каталог: ").map(_.map(p => Restore(e.id, RestoreTarget.Directory(p))))
              case ReplaceChoice => dialog.confirm("Заменить файл по исходному пути?", Restore(e.id, RestoreTarget.ReplaceFile))
            }
          }
        })) ++
      when(Rules.expired(s.data.quarantine, System.currentTimeMillis()).nonEmpty)(
        item("Показать просроченные", ListExpired),
        MenuItem("Удалить все просроченные", () => dialog.confirm("Удаление без возможности восстановления.",
          Purge(Rules.expired(s.data.quarantine, System.currentTimeMillis()).map(_.id)))),
        MenuItem("Удалить один просроченный", () => dialog.andThen(dialog.choose("Просроченный объект",
          Rules.expired(s.data.quarantine, System.currentTimeMillis()).map(e => e.originalPath -> e.id)))(id =>
            dialog.confirm("Удалить безвозвратно?", Purge(List(id)))))) ++
      when(s.data.quarantine.nonEmpty)(MenuItem("Продлить хранение", () =>
        dialog.andThen(dialog.choose("Объект", entries(s)))(e =>
          dialog.number("Добавить дней: ", 1, 36500).map(_.map(days => Extend(e.id, days))))))
    case Page.Reports =>
      when(s.scan.nonEmpty)(item("Отчёт сканирования", Command.ScanReport), item("Сохранить отчёт в файл", ExportReport)) ++
      when(s.data.quarantine.nonEmpty)(item("Статистика карантина", QuarantineReport)) ++
      when(s.data.history.nonEmpty)(item("Статистика истории", HistoryReport))
  }

  }

  def read(page: Page, s: Session): Either[AppError, Option[Command]] = {
    console.printLine("\n" + page.title)
    val available = items(page, s)
    val choices = available.zipWithIndex.map { case (entry, index) =>
      val key = (index + 1).toString
      console.printLine(s"$key - ${entry.label}")
      key -> entry
    }.toMap
    console.printLine(if (page == Page.Main) "0 - Выход" else "0 - Назад")
    dialog.line("Выбор: ").fold[Either[AppError, Option[Command]]](Right(None)) { key =>
      if (key == "0") Right(Some(if (page == Page.Main) Exit else Back))
      else choices.get(key).toRight(UnknownChoice(key)).flatMap(_.prepare())
    }
  }
}
