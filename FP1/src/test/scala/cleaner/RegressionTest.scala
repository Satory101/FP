package cleaner

import cleaner.model._
import cleaner.model.AppError._
import cleaner.domain.Defaults
import cleaner.storage.{Codec, FileSystem, Repository}
import cleaner.service.{Application, Scanner, Safety}
import cleaner.cli.{Console, Dialog, Menu}
import java.nio.file._
import java.nio.file.attribute.FileTime
import java.nio.charset.StandardCharsets.UTF_8
import scala.collection.mutable.ListBuffer

object RegressionTest {
  private var count = 0
  private def check(name: String)(body: => Boolean): Unit = {
    assert(body, name)
    count += 1
    println("OK: " + name)
  }
  private def value[A](result: Either[AppError, A]): A = result.fold(e => sys.error(e.toString), identity)
  private def write(p: Path, text: String): Unit = {
    Files.createDirectories(p.getParent)
    Files.write(p, text.getBytes(UTF_8))
    ()
  }
  private def old(p: Path): Unit = Files.setLastModifiedTime(p, FileTime.fromMillis(System.currentTimeMillis() - 100L * 3600000L))
  private class FakeConsole(var input: List[String] = Nil) extends Console {
    val output = ListBuffer.empty[String]
    def printLine(s: String): Unit = { output += s; () }
    def read(prompt: String): String = input match {
      case x :: xs => input = xs; x
      case Nil => sys.error("Нет подготовленного ввода для теста")
    }
  }

  def main(args: Array[String]): Unit = {
    val temp = Files.createTempDirectory("fp1-regression-")
    try {
      val repo = Repository.isolated(temp.resolve("data"))
      val app = new Application(repo)
      val initial = value(app.load())
      val console = new FakeConsole
      val menu = new Menu(new Dialog(console), console)
      def labels(page: Page, s: Session): List[String] = menu.items(page, s).map(_.label)
      check("Первый запуск: config создан, состояние и сканирование отсутствуют") {
        Files.exists(repo.configFile) && initial.data == AppState(Nil, Nil) && initial.scan.isEmpty
      }
      check("Главное меню без недоступных разделов") {
        labels(Page.Main, initial) == List("Точки поиска", "Правила и профили", "Перезагрузить config")
      }
      check("Пустые точки: доступно только добавление") {
        labels(Page.Roots, initial) == List("Добавить точку")
      }
      console.input = List("99")
      check("Скрытый номер невозможно вызвать") { menu.read(Page.Main, initial) == Left(UnknownChoice("99")) }
      console.input = List("1")
      check("Разбор меню возвращает Command ADT") { menu.read(Page.Main, initial) == Right(Some(Command.Open(Page.Roots))) }
      console.input = List("0")
      check("Возврат из подменю типизирован") { menu.read(Page.Roots, initial) == Right(Some(Command.Back)) }
      console.input = List(":назад")
      check("Отмена ввода — None") { menu.read(Page.Main, initial) == Right(None) }
      console.input = List("abc", "2147483648")
      val dialog = new Dialog(console)
      check("Нечисловой ввод — типизированная ошибка") { dialog.number("", 0, 30).isLeft }
      check("Переполнение числа — типизированная ошибка") { dialog.number("", 0, 30).isLeft }
      console.input = List("")
      check("Пустой Enter не считается отменой обязательного поля") { dialog.text("").isLeft }
      check("Нет активных точек — отдельный вариант ошибки") {
        Scanner.scan(initial.config, System.currentTimeMillis()) == Left(NoEnabledRoots)
      }
      val work = temp.resolve("work")
      Files.createDirectories(work)
      val root = SearchRoot("r1", "Рабочие файлы", work.toString, "full", 10, true, List("keep"))
      val configured = value(app.changeRoot(initial, root, edit = false))
      check("Точка сохраняется и читается после запуска") { value(app.load()).config.roots == configured.config.roots }
      check("Дублирующий id — DuplicateRoot") { app.changeRoot(configured, root, edit = false) == Left(DuplicateRoot("r1")) }
      check("Удаление отсутствующей точки — RootNotFound") { app.removeRoot(configured, "missing") == Left(RootNotFound("missing")) }
      check("Неизвестный профиль — ProfileNotFound") {
        app.changeRoot(configured, root.copy(profile = "missing"), edit = true) == Left(ProfileNotFound("missing"))
      }
      check("Домашний каталог защищён") {
        Safety.root(root.copy(path = System.getProperty("user.home")), configured.config).isLeft
      }
      check("Корень файловой системы защищён") { Safety.root(root.copy(path = "/"), configured.config).isLeft }
      check("Каталог, содержащий карантин, защищён") {
        Safety.root(root.copy(path = temp.toString), configured.config).isLeft
      }
      check("Карантин и вложенный каталог защищены") {
        Files.createDirectories(Paths.get(configured.config.quarantineDirectory).resolve("inner"))
        Safety.root(root.copy(path = configured.config.quarantineDirectory), configured.config).isLeft &&
          Safety.root(root.copy(path = Paths.get(configured.config.quarantineDirectory, "inner").toString), configured.config).isLeft
      }
      val emptyScan = value(app.scan(configured)).session
      check("Успешное сканирование без кандидатов отличается от отсутствия сканирования") {
        emptyScan.scan.exists(_.candidates.isEmpty) && labels(Page.Scan, emptyScan).contains("Показать результаты") &&
          !labels(Page.Scan, emptyScan).contains("Выбрать все")
      }
      val project = work.resolve("project")
      write(project.resolve("build.sbt"), "name := \"demo\"")
      write(project.resolve("target/x.bin"), "build output")
      write(project.resolve("target/sub/old.tmp"), "nested")
      old(project.resolve("target/sub/old.tmp"))
      write(work.resolve("unknown/target/x.bin"), "must stay")
      write(work.resolve("old.tmp"), "temporary")
      old(work.resolve("old.tmp"))
      write(work.resolve("recent.tmp"), "new")
      write(work.resolve("download.part"), "incomplete")
      old(work.resolve("download.part"))
      write(work.resolve("keep/old.tmp"), "excluded")
      old(work.resolve("keep/old.tmp"))
      write(work.resolve("not-matched.txt"), "normal file")
      val scan = value(app.scan(configured)).session
      val paths = scan.candidates.map(_.path).toSet
      check("Правила возраста, расширений и маркеров проектов") {
        paths == Set(project.resolve("target").toString, work.resolve("old.tmp").toString, work.resolve("download.part").toString)
      }
      check("Вложенный кандидат не дублирует выбранный каталог") {
        !paths(project.resolve("target/sub/old.tmp").toString)
      }
      check("Исключённые файлы не попадают в результаты") { !paths(work.resolve("keep/old.tmp").toString) }
      val overlap = configured.config.copy(roots = List(root, root.copy(id = "r2", path = project.toString)))
      check("Пересекающиеся точки не дублируют результаты") {
        value(Scanner.scan(overlap, System.currentTimeMillis())).snapshot.candidates.size == 3
      }
      check("Исключение внутри build-каталога защищает весь выбранный каталог") {
        write(project.resolve("target/keep.txt"), "excluded")
        val result = value(Scanner.scan(configured.config, System.currentTimeMillis()))
        val okay = !result.snapshot.candidates.exists(_.path == project.resolve("target").toString)
        Files.delete(project.resolve("target/keep.txt"))
        okay
      }
      val selected = value(app.select(scan, Selection.All))
      check("Выбор всех: пункт исчезает, появляются план и перенос") {
        selected.selected.size == 3 && !labels(Page.Scan, selected).contains("Выбрать все") &&
          labels(Page.Scan, selected).contains("Показать план")
      }
      val toggled = value(app.select(selected, Selection.One(work.resolve("old.tmp").toString)))
      check("Повторный выбор снимает отметку") { toggled.selected.size == 2 }
      val category = value(app.select(scan, Selection.Category("editor-temporary")))
      check("Выбор по категории") { category.selected.map(_.path) == List(work.resolve("old.tmp").toString) }
      val byRule = value(app.select(scan, Selection.Rule("incomplete-downloads")))
      check("Выбор по правилу") { byRule.selected.map(_.path) == List(work.resolve("download.part").toString) }
      check("Отсутствующий кандидат — CandidateNotFound") {
        app.select(scan, Selection.One("missing")) == Left(CandidateNotFound("missing"))
      }
      check("Перенос без выбора — NoSelection") { app.moveSelected(scan) == Left(NoSelection) }
      write(work.resolve("old.tmp"), "changed")
      val rejected = value(app.moveSelected(category))
      check("Изменившийся файл не переносится") {
        rejected.completed == 0 && rejected.warnings.exists(_.isInstanceOf[ObjectChanged]) && Files.exists(work.resolve("old.tmp"))
      }
      old(work.resolve("old.tmp"))
      val rescanned = value(app.scan(configured)).session
      val all = value(app.select(rescanned, Selection.All))
      val moved = value(app.moveSelected(all))
      check("Перенос файлов и каталога в карантин") {
        moved.completed == 3 && moved.warnings.isEmpty && moved.session.data.quarantine.size == 3 &&
          moved.session.data.quarantine.forall(e => Files.exists(Paths.get(e.quarantinePath))) &&
          !Files.exists(project.resolve("target")) && moved.session.selected.isEmpty
      }
      check("Данные карантина сохраняются между запусками") {
        value(app.load()).data.quarantine == moved.session.data.quarantine
      }
      check("Удаление до истечения срока запрещено") {
        val change = value(app.purge(moved.session, moved.session.data.quarantine.map(_.id)))
        change.completed == 0 && change.warnings.forall(_.isInstanceOf[NotExpired])
      }
      val e = moved.session.data.quarantine.find(_.originalPath == work.resolve("old.tmp").toString).get
      check("Произвольный путь в записи карантина защищён") {
        Safety.quarantinePath(e.copy(quarantinePath = work.resolve("not-matched.txt").toString), configured.config).isLeft
      }
      write(work.resolve("old.tmp"), "existing")
      check("Конфликт пути не перезаписывает файл автоматически") {
        app.restore(moved.session, e.id, RestoreTarget.Original) == Left(DestinationExists(e.originalPath))
      }
      check("Новое имя не позволяет выходить из каталога") {
        app.restore(moved.session, e.id, RestoreTarget.Rename("../escape")).isLeft
      }
      val renamed = value(app.restore(moved.session, e.id, RestoreTarget.Rename("restored.tmp")))
      check("Восстановление под другим именем") {
        renamed.completed == 1 && Files.exists(work.resolve("restored.tmp")) &&
          new String(Files.readAllBytes(work.resolve("old.tmp")), UTF_8) == "existing"
      }
      val directoryEntry = renamed.session.data.quarantine.find(_.objectType == "directory").get
      val restoredDir = value(app.restore(renamed.session, directoryEntry.id, RestoreTarget.Original))
      check("Восстановление каталога с содержимым") {
        Files.exists(project.resolve("target/x.bin")) && restoredDir.session.scan.isEmpty
      }
      val remaining = restoredDir.session.data.quarantine.head
      val other = temp.resolve("other")
      Files.createDirectories(other)
      val elsewhere = value(app.restore(restoredDir.session, remaining.id, RestoreTarget.Directory(other.toString)))
      check("Восстановление в другой каталог") {
        Files.exists(other.resolve(remaining.name)) && elsewhere.session.data.quarantine.isEmpty
      }
      val again = value(app.scan(elsewhere.session)).session
      val one = value(app.select(again, Selection.One(work.resolve("restored.tmp").toString)))
      val againMoved = value(app.moveSelected(one)).session
      val replaceEntry = againMoved.data.quarantine.head
      write(Paths.get(replaceEntry.originalPath), "replacement backup")
      val replaced = value(app.restore(againMoved, replaceEntry.id, RestoreTarget.ReplaceFile))
      check("Замена восстанавливает объект, сохраняя прежний файл в карантине") {
        replaced.completed == 1 && replaced.session.data.quarantine.size == 1 &&
          new String(Files.readAllBytes(Paths.get(replaced.session.data.quarantine.head.quarantinePath)), UTF_8) == "replacement backup"
      }
      val extended = value(app.extend(replaced.session, replaced.session.data.quarantine.head.id, 3))
      check("Продление срока сохранено") {
        extended.data.quarantine.head.retentionDays == replaced.session.data.quarantine.head.retentionDays + 3 &&
          value(app.load()).data == extended.data
      }
      check("Нулевое продление — InvalidInput") { app.extend(extended, extended.data.quarantine.head.id, 0).isLeft }
      val expiredData = extended.data.copy(quarantine = extended.data.quarantine.map(x => x.copy(deleteAfter = x.movedAt)))
      value(repo.saveState(extended.config, expiredData))
      val exp = extended.copy(data = expiredData)
      check("Просроченные действия появляются по сроку") {
        labels(Page.Quarantine, exp).contains("Удалить все просроченные")
      }
      val purged = value(app.purge(exp, exp.data.quarantine.map(_.id)))
      check("Удаление просроченного объекта и записи") {
        purged.completed == 1 && purged.session.data.quarantine.isEmpty &&
          !Files.exists(Paths.get(exp.data.quarantine.head.quarantinePath)) && value(app.load()).data == purged.session.data
      }
      val edited = value(app.changeRoot(scan, root.copy(enabled = false), edit = true))
      check("Редактирование сбрасывает результаты и скрывает сканирование без активных точек") {
        edited.scan.isEmpty && !labels(Page.Main, edited).contains("Сканирование")
      }
      value(repo.saveConfig(configured.config))
      val configRoundtrip = value(Codec.parseConfig(Codec.configLines(configured.config), Defaults.config, "fixture"))
      check("Совместимый формат config ЛР0: Base64, ROOT, PROFILE, RULE") { configRoundtrip == configured.config }
      check("Совместимый формат state ЛР0: QUARANTINE, HISTORY") {
        value(Codec.parseState(Codec.stateLines(exp.data), "fixture")) == exp.data
      }
      check("Повреждённая строка не игнорируется") {
        Codec.parseState(List("QUARANTINE|broken"), "state") match {
          case Left(_: CorruptData) => true
          case _ => false
        }
      }
      check("Некорректное число в config не вызывает исключение") {
        Codec.parseConfig(List("maximumScanDepth=abc"), Defaults.config, "config").isLeft
      }
      check("Некорректный Base64 не вызывает исключение") {
        Codec.parseConfig(List("stateFile=***"), Defaults.config, "config").isLeft
      }
      val corrupted = "HISTORY|broken"
      write(Paths.get(configured.config.stateFile), corrupted)
      check("Повреждённое состояние останавливает загрузку без перезаписи") {
        app.load().isLeft && new String(Files.readAllBytes(Paths.get(configured.config.stateFile)), UTF_8) == corrupted
      }
      value(repo.saveState(configured.config, AppState(Nil, Nil)))
      val failRepo = new Repository(repo.configFile, repo.defaults) {
        override def saveState(c: AppConfig, s: AppState): Either[AppError, Unit] =
          Left(IoFailure("тест записи", c.stateFile, "нет доступа"))
      }
      val failApp = new Application(failRepo)
      val failScan = value(app.scan(configured)).session
      val failSelected = value(app.select(failScan, Selection.All))
      val failedMove = value(failApp.moveSelected(failSelected))
      check("Ошибка записи журнала предотвращает перенос") {
        failedMove.completed == 0 && failSelected.selected.forall(c => Files.exists(Paths.get(c.path)))
      }
      var writes = 0
      val finalFailRepo = new Repository(repo.configFile, repo.defaults) {
        override def saveState(c: AppConfig, s: AppState): Either[AppError, Unit] = {
          writes += 1
          if (writes == 2) Left(IoFailure("тест", c.stateFile, "финальная запись")) else super.saveState(c, s)
        }
      }
      val journalApp = new Application(finalFailRepo)
      val firstOnly = value(app.select(failScan, Selection.One(failScan.candidates.head.path)))
      val journalMove = value(journalApp.moveSelected(firstOnly))
      check("Финальная ошибка записи возвращает фактическое состояние и предупреждение") {
        journalMove.completed == 1 && journalMove.warnings.nonEmpty && journalMove.session.data.quarantine.size == 1
      }
      val recovered = value(app.load())
      check("После прерывания перенос восстанавливается из журнала") {
        recovered.data.quarantine.size == 1 && recovered.data.quarantine.head.status == "waiting"
      }
      val disappearing = recovered.data.quarantine.head
      value(repo.saveState(recovered.config, recovered.data.copy(quarantine = List(disappearing.copy(status = "deleting")))))
      value(FileSystem.deleteTree(Paths.get(disappearing.quarantinePath)))
      check("После прерывания удаления устаревшая запись удаляется") { value(app.load()).data.quarantine.isEmpty }
      val outside = temp.resolve("outside")
      write(outside.resolve("external.tmp"), "external")
      old(outside.resolve("external.tmp"))
      Files.createSymbolicLink(work.resolve("external-link"), outside)
      val withLinks = value(Scanner.scan(configured.config.copy(followSymbolicLinks = true), System.currentTimeMillis()))
      check("Символическая ссылка не выводит поиск за пределы точки") {
        !withLinks.snapshot.candidates.exists(_.path.startsWith(outside.toString))
      }
      check("Символическая ссылка не обходит защиту root") {
        Files.createSymbolicLink(temp.resolve("alias"), Paths.get(configured.config.quarantineDirectory))
        Safety.root(root.copy(path = temp.resolve("alias").toString), configured.config).isLeft
      }
      println(s"Проверок пройдено: $count")
    } finally value(FileSystem.deleteTree(temp))
  }
}
