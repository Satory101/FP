package cleaner.cli

import cleaner.IO
import cleaner.model.{AppError, Command, Page, Selection, RestoreTarget, QuarantineEntry, Session}
import cleaner.model.Command.{
  Open, Back, Exit, ListRoots, AddRoot, EditRoot, RemoveRoot, StartScan, ListCandidates, Select,
  ListSelected, ShowPlan, ClearSelection, MoveSelected, ListQuarantine, Restore, ListExpired, Purge,
  Extend, ShowHistory, ShowRules, Reload, QuarantineReport, HistoryReport, ExportReport
}
import cleaner.model.AppError.UnknownChoice
import cleaner.domain.Rules
import cleaner.service.Safety
import java.nio.file.{Files, Paths, LinkOption}

case class MenuItem(label: String, prepare: () => IO[Either[AppError, Option[Command]]])

class Menu(dialog: Dialog, console: Console) {
  private type Result = Either[AppError, Option[Command]]

  private sealed trait ConflictChoice
  private case object RenameChoice extends ConflictChoice
  private case object DirectoryChoice extends ConflictChoice
  private case object ReplaceChoice extends ConflictChoice
  private def item(label: String, command: Command): MenuItem = MenuItem(label, () => IO.pure[Result](Right(Some(command))))
  private def when(condition: Boolean)(items: MenuItem*): List[MenuItem] =
    if (condition) items.toList else List.empty
  private def roots(s: Session) = s.config.roots.map(r => s"${r.id}: ${r.name}" -> r)
  private def entries(s: Session) = s.data.quarantine.map(e => s"${e.id}: ${e.originalPath}" -> e)
  private def activeFile(e: QuarantineEntry): Boolean =
    scala.util.Try(Files.exists(Paths.get(e.quarantinePath), LinkOption.NOFOLLOW_LINKS)).getOrElse(false)

  def items(page: Page, s: Session): IO[List[MenuItem]] = IO.delay {
    val canScan = s.config.roots.exists { root =>
      root.enabled && Safety.root(root, s.config).isRight
    }
    page match {
      case Page.Main => mainItems(s, canScan)
      case Page.Roots => rootItems(s)
      case Page.Scan => scanItems(s, canScan)
      case Page.Quarantine => quarantineItems(s)
      case Page.Reports => reportItems(s)
    }
  }

  private def mainItems(s: Session, canScan: Boolean): List[MenuItem] = {
    List(item("Точки поиска", Open(Page.Roots))) ++
    when(canScan)(item("Сканирование", Open(Page.Scan))) ++
    when(s.selected.nonEmpty || s.data.quarantine.nonEmpty)(item("Карантин", Open(Page.Quarantine))) ++
    when(s.data.history.nonEmpty)(item("История", ShowHistory)) ++
    when(s.scan.nonEmpty || s.data.quarantine.nonEmpty || s.data.history.nonEmpty)(item("Отчёты", Open(Page.Reports))) ++
    List(item("Правила и профили", ShowRules), item("Перезагрузить config", Reload))
  }

  private def rootItems(s: Session): List[MenuItem] = {
    when(s.config.roots.nonEmpty)(item("Показать точки", ListRoots)) ++
    when(s.config.profiles.nonEmpty)(
      MenuItem("Добавить точку", () => dialog.root(s, None).map[Command](root => AddRoot(root)).io)
    ) ++
    when(s.config.roots.nonEmpty)(
      MenuItem("Изменить точку", () => {
        dialog.choose("Точка", roots(s)).flatMap { old =>
          dialog.root(s, Some(old)).map[Command](root => EditRoot(root))
        }.io
      }),
      MenuItem("Удалить точку", () => {
        val input = for {
          root <- dialog.choose("Точка", roots(s))
          command <- dialog.confirm[Command]("Удалить точку " + root.name + "? Файлы останутся на месте.", RemoveRoot(root.id))
        } yield command
        input.io
      })
    )
  }

  private def scanItems(s: Session, canScan: Boolean): List[MenuItem] = {
    val hasUnselected = s.candidates.exists { candidate =>
      !s.selected.exists(selected => selected.path == candidate.path)
    }
    when(canScan)(item("Начать сканирование", StartScan)) ++
    when(s.scan.nonEmpty)(item("Показать результаты", ListCandidates)) ++
    when(s.candidates.nonEmpty)(MenuItem("Выбрать / снять выбор объекта", () =>
      dialog.choose("Объект", s.candidates.map(c => c.relativePath -> c.path))
        .map[Command](path => Select(Selection.One(path))).io)) ++
    when(hasUnselected)(item("Выбрать все", Select(Selection.All))) ++
    when(s.candidates.nonEmpty)(
      MenuItem("Выбрать по категории", () => {
        val categories = s.candidates.map(candidate => candidate.category).distinct.sorted
        dialog.choose("Категория", categories.map(name => name -> name))
          .map[Command](name => Select(Selection.Category(name))).io
      }),
      MenuItem("Выбрать по правилу", () => {
        val rules = s.candidates.map(candidate => candidate.ruleId).distinct.sorted
        dialog.choose("Правило", rules.map(id => id -> id))
          .map[Command](id => Select(Selection.Rule(id))).io
      })) ++
    when(s.selected.nonEmpty)(item("Показать выбранные", ListSelected), item("Показать план", ShowPlan),
      item("Переместить выбранные в карантин", MoveSelected), item("Сбросить выбор", ClearSelection))
  }

  private def quarantineItems(s: Session): List[MenuItem] = {
    when(s.selected.nonEmpty)(item("Добавить выбранные в карантин", MoveSelected)) ++
    when(s.data.quarantine.nonEmpty)(item("Показать карантин", ListQuarantine)) ++
    when(s.data.quarantine.exists(activeFile))(MenuItem("Восстановить", () =>
      IO.delay(entries(s).filter { case (label, entry) => activeFile(entry) }).flatMap { available =>
        dialog.choose("Объект", available).flatMap(restoreCommand).io
      })) ++
    when(Rules.expired(s.data.quarantine, System.currentTimeMillis()).nonEmpty)(
      item("Показать просроченные", ListExpired),
      MenuItem("Удалить все просроченные", () =>
        IO.delay(Rules.expired(s.data.quarantine, System.currentTimeMillis()).map(entry => entry.id)).flatMap { ids =>
          dialog.confirm[Command]("Удаление без возможности восстановления.", Purge(ids)).io
        }),
      MenuItem("Удалить один просроченный", () =>
        IO.delay(Rules.expired(s.data.quarantine, System.currentTimeMillis()).map(e => e.originalPath -> e.id)).flatMap { expired =>
          val input = for {
            id <- dialog.choose("Просроченный объект", expired)
            command <- dialog.confirm[Command]("Удалить безвозвратно?", Purge(List(id)))
          } yield command
          input.io
        })) ++
    when(s.data.quarantine.nonEmpty)(MenuItem("Продлить хранение", () => {
      dialog.choose("Объект", entries(s)).flatMap { entry =>
        dialog.number("Добавить дней: ", 1, 36500).map[Command](days => Extend(entry.id, days))
      }.io
    }))
  }

  private def reportItems(s: Session): List[MenuItem] = {
    when(s.scan.nonEmpty)(item("Отчёт сканирования", Command.ScanReport), item("Сохранить отчёт в файл", ExportReport)) ++
    when(s.data.quarantine.nonEmpty)(item("Статистика карантина", QuarantineReport)) ++
    when(s.data.history.nonEmpty)(item("Статистика истории", HistoryReport))
  }

  private def restoreCommand(entry: QuarantineEntry): Input[Command] = {
    val checkPath = IO.delay {
      val original = scala.util.Try(Paths.get(entry.originalPath)).toOption
      val occupied = original.exists(path => Files.exists(path, LinkOption.NOFOLLOW_LINKS))
      val replaceable = original.exists(path => Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS))
      (occupied, replaceable)
    }

    val action = checkPath.flatMap[Result] {
      case (false, replaceable) =>
        val command = Restore(entry.id, RestoreTarget.Original)
        IO.pure[Result](Right(Some(command)))
      case (true, replaceable) =>
        chooseRestoreTarget(entry, replaceable).io
    }
    Input[Command](action)
  }

  private def chooseRestoreTarget(entry: QuarantineEntry, replaceable: Boolean): Input[Command] = {
    val choices: List[(String, ConflictChoice)] = List(
      "Другое имя" -> RenameChoice, "Другой каталог" -> DirectoryChoice
    )
    val availableChoices =
      if (replaceable) choices :+ ("Заменить файл (текущий файл сохранится в карантине)" -> ReplaceChoice)
      else choices

    dialog.choose("Исходный путь занят", availableChoices).flatMap[Command] {
      case RenameChoice =>
        dialog.text("Новое имя: ")
          .map[Command](name => Restore(entry.id, RestoreTarget.Rename(name)))
      case DirectoryChoice =>
        dialog.text("Каталог: ")
          .map[Command](path => Restore(entry.id, RestoreTarget.Directory(path)))
      case ReplaceChoice =>
        val command = Restore(entry.id, RestoreTarget.ReplaceFile)
        dialog.confirm[Command]("Заменить файл по исходному пути?", command)
    }
  }

  def read(page: Page, s: Session): IO[Either[AppError, Option[Command]]] = for {
    titlePrinted <- console.printLine("\n" + page.title)
    available <- items(page, s)
    numbered = available.zipWithIndex
    choices = numbered.map { case (entry, index) => (index + 1).toString -> entry }.toMap
    lines = numbered.map { case (entry, index) => s"${index + 1} - ${entry.label}" }
    itemsPrinted <- console.printLines(lines)
    backPrinted <- console.printLine(if (page == Page.Main) "0 - Выход" else "0 - Назад")
    key <- dialog.line("Выбор: ")
    result <- key match {
      case None => IO.pure[Result](Right(None))
      case Some("0") => IO.pure[Result](Right(Some(if (page == Page.Main) Exit else Back)))
      case Some(value) => choices.get(value).toRight(UnknownChoice(value)) match {
        case Left(error) => IO.pure[Result](Left(error))
        case Right(entry) => entry.prepare()
      }
    }
  } yield result
}
