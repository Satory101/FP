package cleaner.cli

import cleaner.IO
import cleaner.model.{AppError, Command, Page, Session}
import cleaner.model.Command.{
  Open, Back, Exit, ListRoots, AddRoot, EditRoot, RemoveRoot, StartScan, ListCandidates, Select,
  ListSelected, ShowPlan, ClearSelection, MoveSelected, ListQuarantine, Restore, ListExpired, Purge,
  Extend, ShowHistory, ShowRules, Reload, QuarantineReport, HistoryReport, ExportReport
}
import cleaner.model.AppError.ActionUnavailable
import cleaner.domain.Rules
import cleaner.service.{Application, Change}
import cleaner.storage.FileSystem

class Controller(app: Application, console: Console) {
  private val dialog = new Dialog(console)
  private val menu = new Menu(dialog, console)
  private case class State(session: Session, pages: List[Page], running: Boolean)

  private def show(lines: List[String]): IO[Unit] = console.printLines(lines)
  private def error(e: AppError): IO[Unit] = console.printLine(Renderer.error(e))

  private def update(state: State, result: Either[AppError, Session], message: String): IO[State] = result match {
    case Left(e) => error(e).map(printed => state)
    case Right(next) => console.printLine(message).map(printed => state.copy(session = next))
  }

  private def changed(state: State, result: Either[AppError, Change], message: String): IO[State] = result match {
    case Left(e) => error(e).map(printed => state)
    case Right(change) =>
      val next = state.copy(session = change.session)
      for {
        messagePrinted <- console.printLine(message + change.completed)
        warningsPrinted <- show(change.warnings.map(Renderer.error))
        logged <- IO.delay(FileSystem.log(next.session.config.logFile, message + change.completed))
        logHandled <- logged.fold(error, saved => IO.pure(()))
      } yield next
  }

  private def saveAndExit(state: State): IO[State] = app.saveAll(state.session).flatMap {
    case Left(e) => error(e).map(printed => state)
    case Right(saved) => console.printLine("Сохранено. Выход").map(printed => state.copy(running = false))
  }

  private def scanReport(s: Session): IO[Unit] =
    s.scan.fold(IO.pure(()))(snapshot => show(Renderer.scanReport(snapshot)))

  private def execute(state: State, command: Command): IO[State] = {
    val session = state.session
    command match {
      case Open(page) =>
        val pages = List(page) ++ state.pages
        IO.pure(state.copy(pages = pages))
      case Back =>
        val remaining = state.pages.drop(1)
        val pages = if (remaining.isEmpty) List(Page.Main) else remaining
        IO.pure(state.copy(pages = pages))
      case Exit => saveAndExit(state)
      case ListRoots => show(Renderer.roots(session)).map(printed => state)
      case AddRoot(root) => app.changeRoot(session, root, edit = false)
        .flatMap(result => update(state, result, "Точка добавлена"))
      case EditRoot(root) => app.changeRoot(session, root, edit = true)
        .flatMap(result => update(state, result, "Точка изменена. Результаты сканирования сброшены"))
      case RemoveRoot(id) => app.removeRoot(session, id)
        .flatMap(result => update(state, result, "Точка удалена. Результаты сканирования сброшены"))



      case StartScan => for {
        result <- app.scan(session)
        next <- changed(state, result, "Сканирование завершено. Обработано точек: ")
        reportPrinted <- scanReport(next.session)
      } yield next


      case ListCandidates =>
        val selectedPaths = session.scan.map(snapshot => snapshot.selected).getOrElse(Set.empty[String])
        val lines = Renderer.candidates(session.candidates, selectedPaths)
        show(lines).map(printed => state)

      case Select(selection) => update(state, app.select(session, selection), "Выбор обновлён")

      case ListSelected =>

        val selected = session.selected
        val selectedPaths = selected.map(candidate => candidate.path).toSet
        val lines = Renderer.candidates(selected, selectedPaths)
        show(lines).map(printed => state)
      case ShowPlan => show(Renderer.plan(session.selected)).map(printed => state)
      case ClearSelection =>
        val scan = session.scan.map(snapshot => snapshot.copy(selected = Set.empty))
        val newSession = session.copy(scan = scan)
        IO.pure(state.copy(session = newSession))
      case MoveSelected => for {
        planPrinted <- show(Renderer.plan(session.selected))
        answer <- dialog.confirm("Переместить выбранные объекты?", MoveSelected).io
        next <- answer match {
          case Left(e) => error(e).map(printed => state)
          case Right(None) => IO.pure(state)
          case Right(Some(confirmed)) => app.moveSelected(session).flatMap(result => changed(state, result, "Перемещено: "))
        }
      } yield next
      case ListQuarantine => show(Renderer.quarantine(session.data.quarantine)).map(printed => state)
      case Restore(id, target) => app.restore(session, id, target).flatMap(result => changed(state, result, "Восстановлено: "))
      case ListExpired => for {
        now <- IO.delay(System.currentTimeMillis())
        quarantinePrinted <- show(Renderer.quarantine(Rules.expired(session.data.quarantine, now)))
      } yield state
      case Purge(ids) => app.purge(session, ids).flatMap(result => changed(state, result, "Удалено: "))
      case Extend(id, days) => app.extend(session, id, days).flatMap(result => update(state, result, "Срок хранения продлён"))
      case ShowHistory => show(Renderer.history(session.data.history)).map(printed => state)
      case ShowRules => show(Renderer.rules(session.config)).map(printed => state)
      case Reload => app.reload().flatMap {
        case Left(e) => error(e).map(printed => state)
        case Right(next) => console.printLine("Config и состояние загружены").map(printed => State(next, List(Page.Main), running = true))
      }
      case Command.ScanReport => scanReport(session).map(printed => state)
      case QuarantineReport =>
        val report = IO.delay(Renderer.quarantineReport(session.data.quarantine))
        report.flatMap(show).map(printed => state)
      case HistoryReport => show(Renderer.historyReport(session.data.history)).map(printed => state)
      case ExportReport => IO.delay {
        session.scan.toRight(ActionUnavailable).flatMap { snapshot =>
          val path = app.repository.configFile.toAbsolutePath.getParent.resolve("report.txt")
          FileSystem.write(path, Renderer.scanReport(snapshot)).map(saved => path)
        }
      }.flatMap {
        case Left(e) => error(e).map(printed => state)
        case Right(path) => console.printLine("Отчёт сохранён: " + path).map(printed => state)
      }
    }
  }

  private def step(state: State): IO[State] = menu.read(state.pages.head, state.session).flatMap {
    case Left(e) => error(e).map(printed => state)
    case Right(None) => IO.pure(state)
    case Right(Some(command)) => execute(state, command)
  }

  def run(initial: Session): IO[Unit] = for {
    greetingPrinted <- console.printLine("Очиститель файлов. Для отмены ввода: :назад. Номера пунктов зависят от доступных действий.")
    now <- IO.delay(System.currentTimeMillis())
    expired = Rules.expired(initial.data.quarantine, now)
    warningPrinted <- if (expired.nonEmpty) console.printLine("Просрочено в карантине: " + expired.size) else IO.pure(())
    loopFinished <- IO.loop(State(initial, List(Page.Main), running = true))(state => state.running)(step)
  } yield ()
}
