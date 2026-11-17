package cleaner.cli

import cleaner.model._
import cleaner.model.Command._
import cleaner.model.AppError._
import cleaner.domain.Rules
import cleaner.service.{Application, Change}
import cleaner.storage.FileSystem

class Controller(app: Application, console: Console) {
  private val dialog = new Dialog(console)
  private val menu = new Menu(dialog, console)
  private def show(lines: List[String]): Unit = lines.foreach(console.printLine)

  def run(initial: Session): Unit = {
    var session = initial
    var pages: List[Page] = List(Page.Main)
    var running = true
    def update(result: Either[AppError, Session], message: String): Unit = result.fold(
      e => console.printLine(Renderer.error(e)),
      next => { session = next; console.printLine(message) })
    def changed(result: Either[AppError, Change], message: String): Unit = result.fold(
      e => console.printLine(Renderer.error(e)),
      result => {
        session = result.session
        console.printLine(message + result.completed)
        show(result.warnings.map(Renderer.error))
        FileSystem.log(session.config.logFile, message + result.completed).left.foreach(e => console.printLine(Renderer.error(e)))
      })
    def saveAndExit(): Unit = app.saveAll(session).fold(
      e => console.printLine(Renderer.error(e)),
      _ => { running = false; console.printLine("Сохранено. Выход") })

    console.printLine("Очиститель файлов. Для отмены ввода: :назад. Номера пунктов зависят от доступных действий.")
    val expired = Rules.expired(session.data.quarantine, System.currentTimeMillis())
    if (expired.nonEmpty) console.printLine("Просрочено в карантине: " + expired.size)
    while (running) {
      menu.read(pages.head, session) match {
        case Left(error) => console.printLine(Renderer.error(error))
        case Right(None) => ()
        case Right(Some(command)) => command match {
          case Open(page) => pages = page :: pages
          case Back => pages = pages.tail match { case Nil => List(Page.Main); case xs => xs }
          case Exit => saveAndExit()
          case ListRoots => show(Renderer.roots(session))
          case AddRoot(root) => update(app.changeRoot(session, root, edit = false), "Точка добавлена")
          case EditRoot(root) => update(app.changeRoot(session, root, edit = true), "Точка изменена. Результаты сканирования сброшены")
          case RemoveRoot(id) => update(app.removeRoot(session, id), "Точка удалена. Результаты сканирования сброшены")
          case StartScan =>
            changed(app.scan(session), "Сканирование завершено. Обработано точек: ")
            session.scan.foreach(s => show(Renderer.scanReport(s)))
          case ListCandidates => show(Renderer.candidates(session.candidates, session.scan.map(_.selected).getOrElse(Set.empty)))
          case Select(selection) => update(app.select(session, selection), "Выбор обновлён")
          case ListSelected => show(Renderer.candidates(session.selected, session.selected.map(_.path).toSet))
          case ShowPlan => show(Renderer.plan(session.selected))
          case ClearSelection => session = session.copy(scan = session.scan.map(_.copy(selected = Set.empty)))
          case MoveSelected =>
            show(Renderer.plan(session.selected))
            dialog.confirm("Переместить выбранные объекты?", MoveSelected) match {
              case Left(e) => console.printLine(Renderer.error(e))
              case Right(Some(_)) => changed(app.moveSelected(session), "Перемещено: ")
              case Right(None) => ()
            }
          case ListQuarantine => show(Renderer.quarantine(session.data.quarantine))
          case Restore(id, target) => changed(app.restore(session, id, target), "Восстановлено: ")
          case ListExpired => show(Renderer.quarantine(Rules.expired(session.data.quarantine, System.currentTimeMillis())))
          case Purge(ids) => changed(app.purge(session, ids), "Удалено: ")
          case Extend(id, days) => update(app.extend(session, id, days), "Срок хранения продлён")
          case ShowHistory => show(Renderer.history(session.data.history))
          case ShowRules => show(Renderer.rules(session.config))
          case Reload => app.reload() match {
            case Left(e) => console.printLine(Renderer.error(e))
            case Right(next) => session = next; pages = List(Page.Main); console.printLine("Config и состояние загружены")
          }
          case Command.ScanReport => session.scan.foreach(s => show(Renderer.scanReport(s)))
          case QuarantineReport => show(Renderer.quarantineReport(session.data.quarantine))
          case HistoryReport => show(Renderer.historyReport(session.data.history))
          case ExportReport => session.scan.toRight(ActionUnavailable).flatMap { snapshot =>
            val path = app.repository.configFile.toAbsolutePath.getParent.resolve("report.txt")
            FileSystem.write(path, Renderer.scanReport(snapshot)).map(_ => path)
          }.fold(e => console.printLine(Renderer.error(e)), p => console.printLine("Отчёт сохранён: " + p))
        }
      }
    }
  }
}
