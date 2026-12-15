package cleaner

import cleaner.cli.{Console, Dialog, Menu, Renderer}
import cleaner.domain.Defaults
import cleaner.model.{SearchRoot, AppState, Session, Candidate, ScanReport, ScanSnapshot, Page}
import cleaner.storage.Codec
import scala.collection.mutable.Queue

object RegressionTest {
  private class TestConsole(answers: List[String]) extends Console {
    private val pending = Queue.from(answers)
    var reads = 0

    def read(prompt: String): IO[String] = IO.delay {
      reads += 1
      pending.dequeue()
    }

    def printLine(text: String): IO[Unit] = IO.pure(())
  }

  def main(args: Array[String]): Unit = {
    val config = Defaults.config
    val session = Session(config, AppState(List.empty, List.empty), None)

    val cancelled = new TestConsole(List("r1", ":назад"))
    val cancelledInput = new Dialog(cancelled).root(session, None)
    assert(cancelled.reads == 0)
    assert(cancelledInput.io.run() == Right(None))
    assert(cancelled.reads == 2)

    val invalid = new TestConsole(List("r1", "Demo", "/tmp", "1", "abc"))
    val invalidInput = new Dialog(invalid).root(session, None)
    assert(invalidInput.io.run().isLeft)
    assert(invalid.reads == 5)

    val valid = new TestConsole(List("r1", "Demo", "/tmp", "1", "3", "1", ".git; cache"))
    val validInput = new Dialog(valid).root(session, None)
    val expected = SearchRoot("r1", "Demo", "/tmp", config.profiles.head.name, 3, true, List(".git", "cache"))
    assert(validInput.io.run() == Right(Some(expected)))
    assert(valid.reads == 7)

    val rejected = new TestConsole(List("нет"))
    val rejectedInput = new Dialog(rejected).confirm("Продолжить?", 5)
    assert(rejectedInput.io.run() == Right(None))
    assert(rejected.reads == 1)

    val menu = new Menu(new Dialog(valid), valid)
    val mainLabels = menu.items(Page.Main, session).run().map(item => item.label)
    assert(mainLabels == List("Точки поиска", "Правила и профили", "Перезагрузить config"))

    val candidate = Candidate("r1", "/tmp/a.tmp", "a.tmp", "file", 1024L,
      "editor-temporary", "temporary-files", "test", 14, 0L)
    val report = ScanReport("r1", "/tmp", "development", 1, List(candidate), 0)
    val snapshot = ScanSnapshot(List(candidate), Set.empty, List(report))
    val lines = Renderer.scanReport(snapshot)
    assert(lines.head == "Отчёт сканирования")
    assert(lines.contains("/tmp (development): проверено 1, найдено 1, ошибок 0"))
    assert(lines.contains(s"После устранения пересечений: 1 объектов, ${Renderer.size(1024L)}"))
    assert(lines.last == s"editor-temporary: 1, ${Renderer.size(1024L)}")

    assert(Codec.parseConfig(Codec.configLines(config), config, "config.txt") == Right(config))
    assert(Codec.parseState(Codec.stateLines(session.data), "state.txt") == Right(session.data))

    var executions = 0
    val delayed = IO.delay {
      executions += 1
      10
    }.map(value => value + 1).flatMap(value => IO.pure(value * 2))
    assert(executions == 0)
    assert(delayed.run() == 22)
    assert(executions == 1)

    println("OK")
  }
}
