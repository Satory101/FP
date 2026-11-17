package cleaner.model

sealed trait Page { def title: String }
object Page {
  case object Main extends Page { val title = "Главное меню" }
  case object Roots extends Page { val title = "Точки поиска" }
  case object Scan extends Page { val title = "Сканирование" }
  case object Quarantine extends Page { val title = "Карантин" }
  case object Reports extends Page { val title = "Отчёты" }
}
sealed trait Selection
object Selection {
  case object All extends Selection
  case class One(path: String) extends Selection
  case class Category(name: String) extends Selection
  case class Rule(id: String) extends Selection
}
sealed trait RestoreTarget
object RestoreTarget {
  case object Original extends RestoreTarget
  case class Rename(name: String) extends RestoreTarget
  case class Directory(path: String) extends RestoreTarget
  case object ReplaceFile extends RestoreTarget
}
sealed trait Command
object Command {
  case class Open(page: Page) extends Command
  case object Back extends Command
  case object Exit extends Command
  case object ListRoots extends Command
  case class AddRoot(root: SearchRoot) extends Command
  case class EditRoot(root: SearchRoot) extends Command
  case class RemoveRoot(id: String) extends Command
  case object StartScan extends Command
  case object ListCandidates extends Command
  case class Select(selection: Selection) extends Command
  case object ListSelected extends Command
  case object ShowPlan extends Command
  case object ClearSelection extends Command
  case object MoveSelected extends Command
  case object ListQuarantine extends Command
  case class Restore(id: String, target: RestoreTarget) extends Command
  case object ListExpired extends Command
  case class Purge(ids: List[String]) extends Command
  case class Extend(id: String, days: Int) extends Command
  case object ShowHistory extends Command
  case object ShowRules extends Command
  case object Reload extends Command
  case object ScanReport extends Command
  case object QuarantineReport extends Command
  case object HistoryReport extends Command
  case object ExportReport extends Command
}
