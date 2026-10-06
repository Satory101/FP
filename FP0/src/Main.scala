import java.nio.charset.StandardCharsets
import java.nio.file._
import java.time.{Instant, ZoneId}
import java.time.format.DateTimeFormatter
import java.util.Base64


case class SearchRoot(
                       id: String,
                       name: String,
                       path: String,
                       profile: String,
                       maxDepth: Int,
                       enabled: Boolean,
                       exclusions: List[String]
                     )


case class CleanupRule(
                        id: String,
                        description: String,
                        category: String,
                        targetType: String,
                        extensions: List[String],
                        exactNames: List[String],
                        minimumAgeHours: Long,
                        retentionDays: Int,
                        priority: Int,
                        enabled: Boolean
                      )


case class CleanupProfile(
                           name: String,
                           categories: List[String]
                         )


case class Candidate(
                      rootId: String,
                      path: String,
                      relativePath: String,
                      objectType: String,
                      size: Long,
                      category: String,
                      ruleId: String,
                      reason: String,
                      retentionDays: Int,
                      lastModified: Long
                    )


case class ScanReport(
                       rootId: String,
                       rootPath: String,
                       profile: String,
                       checkedCount: Int,
                       candidates: List[Candidate],
                       errorCount: Int
                     )


case class ScanState(
                      candidates: List[Candidate],
                      selected: List[Candidate],
                      reports: List[ScanReport]
                    )


case class QuarantineEntry(
                            id: String,
                            originalPath: String,
                            quarantinePath: String,
                            rootId: String,
                            name: String,
                            objectType: String,
                            size: Long,
                            movedAt: Long,
                            retentionDays: Int,
                            deleteAfter: Long,
                            ruleId: String,
                            category: String,
                            status: String
                          )


case class HistoryEntry(
                         id: String,
                         timestamp: Long,
                         operation: String,
                         target: String,
                         status: String,
                         details: String
                       )


case class AppState(
                     quarantine: List[QuarantineEntry],
                     history: List[HistoryEntry]
                   )


case class QuarantineState(
                            quarantine: List[QuarantineEntry],
                            history: List[HistoryEntry],
                            selected: List[Candidate]
                          )


case class AppConfig(
                      quarantineDirectory: String,
                      stateFile: String,
                      logFile: String,
                      defaultProfile: String,
                      defaultRetentionDays: Int,
                      followSymbolicLinks: Boolean,
                      maximumScanDepth: Int,
                      roots: List[SearchRoot],
                      profiles: List[CleanupProfile],
                      rules: List[CleanupRule]
                    )


object Main {

  var activeLogFile: String =
    Paths
      .get(
        System.getProperty("user.home"),
        ".temporary-cleaner",
        "application.log"
      )
      .toString


  def encode(text: String): String = {
    Base64
      .getEncoder
      .encodeToString(
        text.getBytes(StandardCharsets.UTF_8)
      )
  }


  def decode(text: String): String = {
    new String(
      Base64
        .getDecoder
        .decode(text),
      StandardCharsets.UTF_8
    )
  }


  def readInt(message: String): Int = {
    var correct = false
    var number = 0

    while (!correct) {
      print(message)

      try {
        number =
          scala.io.StdIn
            .readLine()
            .trim
            .toInt

        correct = true
      } catch {
        case _: NumberFormatException =>
          println("Введите целое число")
      }
    }

    number
  }


  def readDepth(maximumDepth: Int): Int = {
    var depth = -1

    while (
      depth < 0 ||
        depth > maximumDepth
    ) {

      depth =
        readInt("Глубина поиска: ")

      if (depth < 0) {
        println("Глубина не может быть отрицательной")
      } else if (depth > maximumDepth) {
        println("Максимальная глубина: " + maximumDepth)
      }
    }

    depth
  }


  def askConfirmation(message: String): Boolean = {
    print(message + " (yes/no): ")

    val answer =
      scala.io.StdIn
        .readLine()
        .trim
        .toLowerCase

    answer == "yes" ||
      answer == "y" ||
      answer == "да"
  }


  def formatSize(size: Long): String = {

    if (size < 1024) {
      size + " Б"
    } else if (size < 1024L * 1024L) {
      val value =
        size.toDouble / 1024.0

      f"$value%.2f КБ"
    } else if (
      size <
        1024L *
          1024L *
          1024L
    ) {
      val value =
        size.toDouble /
          (1024.0 * 1024.0)

      f"$value%.2f МБ"
    } else {
      val value =
        size.toDouble /
          (
            1024.0 *
              1024.0 *
              1024.0
            )

      f"$value%.2f ГБ"
    }
  }


  def formatDateTime(timestamp: Long): String = {
    try {
      val formatter =
        DateTimeFormatter
          .ofPattern("dd.MM.yyyy HH:mm:ss")
          .withZone(ZoneId.systemDefault())

      formatter.format(
        Instant.ofEpochMilli(timestamp)
      )
    } catch {
      case _: Exception =>
        "-"
    }
  }


  def getConfigFile(): Path = {
    Paths.get(
      System.getProperty("user.home"),
      ".temporary-cleaner",
      "config.txt"
    )
  }


  def getReportFile(): Path = {
    Paths.get(
      System.getProperty("user.home"),
      ".temporary-cleaner",
      "report.txt"
    )
  }


  def setLogFile(path: String): Unit = {
    activeLogFile = path
  }


  def log(message: String): Unit = {
    try {
      val file =
        Paths.get(activeLogFile)

      val parent =
        file.getParent

      if (
        parent != null &&
          !Files.exists(parent)
      ) {
        Files.createDirectories(parent)
      }

      val time =
        formatDateTime(
          System.currentTimeMillis()
        )

      Files.writeString(
        file,
        s"[$time] $message\n",
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )
    } catch {
      case _: Exception =>
    }
  }


  def createDefaultConfig(): AppConfig = {

    val home =
      System.getProperty("user.home")

    val profiles =
      List(
        CleanupProfile(
          "development",
          List(
            "build-output",
            "editor-temporary"
          )
        ),

        CleanupProfile(
          "downloads",
          List(
            "incomplete-download"
          )
        ),

        CleanupProfile(
          "full",
          List(
            "build-output",
            "editor-temporary",
            "incomplete-download"
          )
        )
      )

    val rules =
      List(
        CleanupRule(
          "temporary-files",
          "Временные файлы редакторов",
          "editor-temporary",
          "file",
          List(".tmp", ".swp"),
          List.empty[String],
          24,
          14,
          50,
          true
        ),

        CleanupRule(
          "incomplete-downloads",
          "Незавершенные загрузки",
          "incomplete-download",
          "file",
          List(".part", ".crdownload"),
          List.empty[String],
          48,
          7,
          70,
          true
        ),

        CleanupRule(
          "build-directories",
          "Результаты сборки",
          "build-output",
          "directory",
          List.empty[String],
          List(
            "target",
            "build",
            "dist",
            "obj"
          ),
          0,
          7,
          80,
          true
        )
      )

    AppConfig(
      quarantineDirectory =
        s"$home/.temporary-cleaner/quarantine",

      stateFile =
        s"$home/.temporary-cleaner/state.txt",

      logFile =
        s"$home/.temporary-cleaner/application.log",

      defaultProfile =
        "development",

      defaultRetentionDays =
        14,

      followSymbolicLinks =
        false,

      maximumScanDepth =
        30,

      roots =
        List.empty[SearchRoot],

      profiles =
        profiles,

      rules =
        rules
    )
  }


  def rootToString(root: SearchRoot): String = {

    val exclusions =
      root.exclusions
        .map(encode)
        .mkString(",")

    List(
      "ROOT",
      encode(root.id),
      encode(root.name),
      encode(root.path),
      encode(root.profile),
      root.maxDepth.toString,
      root.enabled.toString,
      exclusions
    ).mkString("|")
  }


  def profileToString(
                       profile: CleanupProfile
                     ): String = {

    val categories =
      profile.categories
        .map(encode)
        .mkString(",")

    List(
      "PROFILE",
      encode(profile.name),
      categories
    ).mkString("|")
  }


  def ruleToString(
                    rule: CleanupRule
                  ): String = {

    val extensions =
      rule.extensions
        .map(encode)
        .mkString(",")

    val exactNames =
      rule.exactNames
        .map(encode)
        .mkString(",")

    List(
      "RULE",
      encode(rule.id),
      encode(rule.description),
      encode(rule.category),
      encode(rule.targetType),
      extensions,
      exactNames,
      rule.minimumAgeHours.toString,
      rule.retentionDays.toString,
      rule.priority.toString,
      rule.enabled.toString
    ).mkString("|")
  }


  def stringToRoot(
                    parts: Array[String]
                  ): SearchRoot = {

    var exclusions =
      List.empty[String]

    if (
      parts.length > 7 &&
        parts(7).nonEmpty
    ) {
      exclusions =
        parts(7)
          .split(",")
          .toList
          .map(decode)
    }

    SearchRoot(
      decode(parts(1)),
      decode(parts(2)),
      decode(parts(3)),
      decode(parts(4)),
      parts(5).toInt,
      parts(6).toBoolean,
      exclusions
    )
  }


  def stringToProfile(
                       parts: Array[String]
                     ): CleanupProfile = {

    var categories =
      List.empty[String]

    if (
      parts.length > 2 &&
        parts(2).nonEmpty
    ) {
      categories =
        parts(2)
          .split(",")
          .toList
          .map(decode)
    }

    CleanupProfile(
      decode(parts(1)),
      categories
    )
  }


  def stringToRule(
                    parts: Array[String]
                  ): CleanupRule = {

    var extensions =
      List.empty[String]

    var exactNames =
      List.empty[String]

    if (parts(5).nonEmpty) {
      extensions =
        parts(5)
          .split(",")
          .toList
          .map(decode)
    }

    if (parts(6).nonEmpty) {
      exactNames =
        parts(6)
          .split(",")
          .toList
          .map(decode)
    }

    CleanupRule(
      decode(parts(1)),
      decode(parts(2)),
      decode(parts(3)),
      decode(parts(4)),
      extensions,
      exactNames,
      parts(7).toLong,
      parts(8).toInt,
      parts(9).toInt,
      parts(10).toBoolean
    )
  }


  def saveConfig(
                  config: AppConfig
                ): Boolean = {

    try {
      val file =
        getConfigFile()

      val parent =
        file.getParent

      if (
        parent != null &&
          !Files.exists(parent)
      ) {
        Files.createDirectories(parent)
      }

      var lines =
        List.empty[String]

      lines =
        lines :+
          (
            "quarantineDirectory=" +
              encode(
                config.quarantineDirectory
              )
            )

      lines =
        lines :+
          (
            "stateFile=" +
              encode(config.stateFile)
            )

      lines =
        lines :+
          (
            "logFile=" +
              encode(config.logFile)
            )

      lines =
        lines :+
          (
            "defaultProfile=" +
              encode(
                config.defaultProfile
              )
            )

      lines =
        lines :+
          (
            "defaultRetentionDays=" +
              config.defaultRetentionDays
            )

      lines =
        lines :+
          (
            "followSymbolicLinks=" +
              config.followSymbolicLinks
            )

      lines =
        lines :+
          (
            "maximumScanDepth=" +
              config.maximumScanDepth
            )

      config.roots.foreach { root =>
        lines =
          lines :+ rootToString(root)
      }

      config.profiles.foreach {
        profile =>

          lines =
            lines :+
              profileToString(profile)
      }

      config.rules.foreach { rule =>
        lines =
          lines :+
            ruleToString(rule)
      }

      Files.write(
        file,
        lines
          .mkString("\n")
          .getBytes(
            StandardCharsets.UTF_8
          )
      )

      true
    } catch {
      case e: Exception =>
        println(
          "Не удалось сохранить config: " +
            e.getMessage
        )

        false
    }
  }


  def loadConfig(): AppConfig = {

    val defaultConfig =
      createDefaultConfig()

    val file =
      getConfigFile()

    if (!Files.exists(file)) {
      saveConfig(defaultConfig)
      return defaultConfig
    }

    var quarantineDirectory =
      defaultConfig.quarantineDirectory

    var stateFile =
      defaultConfig.stateFile

    var logFile =
      defaultConfig.logFile

    var defaultProfile =
      defaultConfig.defaultProfile

    var defaultRetentionDays =
      defaultConfig.defaultRetentionDays

    var followSymbolicLinks =
      defaultConfig.followSymbolicLinks

    var maximumScanDepth =
      defaultConfig.maximumScanDepth

    var roots =
      List.empty[SearchRoot]

    var profiles =
      List.empty[CleanupProfile]

    var rules =
      List.empty[CleanupRule]

    val lines =
      Files.readAllLines(
        file,
        StandardCharsets.UTF_8
      )

    val iterator =
      lines.iterator()

    while (iterator.hasNext) {

      val line =
        iterator.next().trim

      if (line.nonEmpty) {

        if (
          line.startsWith(
            "quarantineDirectory="
          )
        ) {
          quarantineDirectory =
            decode(
              line.substring(
                "quarantineDirectory=".length
              )
            )

        } else if (
          line.startsWith("stateFile=")
        ) {
          stateFile =
            decode(
              line.substring(
                "stateFile=".length
              )
            )

        } else if (
          line.startsWith("logFile=")
        ) {
          logFile =
            decode(
              line.substring(
                "logFile=".length
              )
            )

        } else if (
          line.startsWith(
            "defaultProfile="
          )
        ) {
          defaultProfile =
            decode(
              line.substring(
                "defaultProfile=".length
              )
            )

        } else if (
          line.startsWith(
            "defaultRetentionDays="
          )
        ) {
          defaultRetentionDays =
            line
              .substring(
                "defaultRetentionDays=".length
              )
              .toInt

        } else if (
          line.startsWith(
            "followSymbolicLinks="
          )
        ) {
          followSymbolicLinks =
            line
              .substring(
                "followSymbolicLinks=".length
              )
              .toBoolean

        } else if (
          line.startsWith(
            "maximumScanDepth="
          )
        ) {
          maximumScanDepth =
            line
              .substring(
                "maximumScanDepth=".length
              )
              .toInt

        } else {

          val parts =
            line.split("\\|", -1)

          parts(0) match {

            case "ROOT" =>
              if (parts.length >= 8) {
                roots =
                  roots :+
                    stringToRoot(parts)
              }

            case "PROFILE" =>
              if (parts.length >= 3) {
                profiles =
                  profiles :+
                    stringToProfile(parts)
              }

            case "RULE" =>
              if (parts.length >= 11) {
                rules =
                  rules :+
                    stringToRule(parts)
              }

            case _ =>
              throw new RuntimeException(
                "Неизвестная строка config"
              )
          }
        }
      }
    }

    AppConfig(
      quarantineDirectory,
      stateFile,
      logFile,
      defaultProfile,
      defaultRetentionDays,
      followSymbolicLinks,
      maximumScanDepth,
      roots,
      profiles,
      rules
    )
  }


  def isDangerousRoot(
                       path: Path,
                       quarantineDirectory: String
                     ): Boolean = {

    try {
      val current =
        path
          .toAbsolutePath
          .normalize()

      val home =
        Paths
          .get(
            System.getProperty(
              "user.home"
            )
          )
          .toAbsolutePath
          .normalize()

      val systemRoot =
        current.getRoot

      val quarantine =
        Paths
          .get(quarantineDirectory)
          .toAbsolutePath
          .normalize()

      if (current == systemRoot)
        return true

      if (current == home)
        return true

      if (current == quarantine)
        return true

      if (
        quarantine.startsWith(current)
      )
        return true

      false

    } catch {
      case _: Exception =>
        true
    }
  }


  def validateConfig(
                      config: AppConfig
                    ): Boolean = {

    var valid = true

    if (
      config.defaultRetentionDays < 0
    ) {
      println(
        "Неверный срок хранения"
      )

      valid = false
    }

    if (
      config.maximumScanDepth < 0
    ) {
      println(
        "Неверная глубина поиска"
      )

      valid = false
    }

    if (
      !config.profiles.exists(
        profile =>
          profile.name ==
            config.defaultProfile
      )
    ) {
      println(
        "Нет профиля по умолчанию"
      )

      valid = false
    }

    config.rules.foreach { rule =>

      val count =
        config.rules.count(
          other =>
            other.id == rule.id
        )

      if (count > 1) {
        println(
          "Повторяется правило: " +
            rule.id
        )

        valid = false
      }

      if (
        rule.retentionDays < 0 ||
          rule.minimumAgeHours < 0
      ) {
        println(
          "Неверные значения правила: " +
            rule.id
        )

        valid = false
      }

      if (
        rule.targetType != "file" &&
          rule.targetType != "directory"
      ) {
        println(
          "Неверный тип правила: " +
            rule.id
        )

        valid = false
      }
    }

    config.profiles.foreach {
      profile =>

        profile.categories.foreach {
          category =>

            if (
              !config.rules.exists(
                rule =>
                  rule.category ==
                    category
              )
            ) {
              println(
                "Нет категории " +
                  category
              )

              valid = false
            }
        }
    }

    config.roots.foreach { root =>

      val count =
        config.roots.count(
          other =>
            other.id == root.id
        )

      if (count > 1) {
        println(
          "Повторяется root: " +
            root.id
        )

        valid = false
      }

      if (
        !config.profiles.exists(
          profile =>
            profile.name ==
              root.profile
        )
      ) {
        println(
          "Нет профиля " +
            root.profile
        )

        valid = false
      }

      try {
        val path =
          Paths.get(root.path)

        if (!Files.exists(path)) {
          println(
            "Не найден путь: " +
              root.path
          )

          valid = false

        } else if (
          !Files.isDirectory(path)
        ) {
          println(
            "Это не каталог: " +
              root.path
          )

          valid = false

        } else if (
          !Files.isReadable(path)
        ) {
          println(
            "Нет доступа: " +
              root.path
          )

          valid = false
        }

        if (
          isDangerousRoot(
            path,
            config.quarantineDirectory
          )
        ) {
          println(
            "Нельзя использовать root: " +
              root.path
          )

          valid = false
        }

      } catch {
        case _: Exception =>
          valid = false
      }
    }

    valid
  }


  def reloadConfig(
                    oldConfig: AppConfig
                  ): AppConfig = {

    try {
      val newConfig =
        loadConfig()

      if (
        validateConfig(newConfig)
      ) {
        println("Config загружен")
        newConfig
      } else {
        println(
          "Ошибка config, оставлен старый"
        )

        oldConfig
      }

    } catch {
      case e: Exception =>
        println(
          "Ошибка config: " +
            e.getMessage
        )

        oldConfig
    }
  }


  def quarantineToString(
                          entry: QuarantineEntry
                        ): String = {

    List(
      "QUARANTINE",
      encode(entry.id),
      encode(entry.originalPath),
      encode(entry.quarantinePath),
      encode(entry.rootId),
      encode(entry.name),
      encode(entry.objectType),
      entry.size.toString,
      entry.movedAt.toString,
      entry.retentionDays.toString,
      entry.deleteAfter.toString,
      encode(entry.ruleId),
      encode(entry.category),
      encode(entry.status)
    ).mkString("|")
  }


  def historyToString(
                       entry: HistoryEntry
                     ): String = {

    List(
      "HISTORY",
      encode(entry.id),
      entry.timestamp.toString,
      encode(entry.operation),
      encode(entry.target),
      encode(entry.status),
      encode(entry.details)
    ).mkString("|")
  }


  def stringToQuarantine(
                          parts: Array[String]
                        ): QuarantineEntry = {

    QuarantineEntry(
      decode(parts(1)),
      decode(parts(2)),
      decode(parts(3)),
      decode(parts(4)),
      decode(parts(5)),
      decode(parts(6)),
      parts(7).toLong,
      parts(8).toLong,
      parts(9).toInt,
      parts(10).toLong,
      decode(parts(11)),
      decode(parts(12)),
      decode(parts(13))
    )
  }


  def stringToHistory(
                       parts: Array[String]
                     ): HistoryEntry = {

    HistoryEntry(
      decode(parts(1)),
      parts(2).toLong,
      decode(parts(3)),
      decode(parts(4)),
      decode(parts(5)),
      decode(parts(6))
    )
  }


  def saveState(
                 quarantine: List[QuarantineEntry],
                 history: List[HistoryEntry],
                 config: AppConfig
               ): Boolean = {

    try {
      val file =
        Paths.get(config.stateFile)

      val parent =
        file.getParent

      if (
        parent != null &&
          !Files.exists(parent)
      ) {
        Files.createDirectories(parent)
      }

      var lines =
        List.empty[String]

      quarantine.foreach { entry =>
        lines =
          lines :+
            quarantineToString(entry)
      }

      history.foreach { entry =>
        lines =
          lines :+
            historyToString(entry)
      }

      Files.write(
        file,
        lines
          .mkString("\n")
          .getBytes(
            StandardCharsets.UTF_8
          )
      )

      true

    } catch {
      case e: Exception =>
        println(
          "Не удалось сохранить состояние: " +
            e.getMessage
        )

        false
    }
  }


  def loadState(
                 config: AppConfig
               ): AppState = {

    var quarantine =
      List.empty[QuarantineEntry]

    var history =
      List.empty[HistoryEntry]

    try {
      val file =
        Paths.get(config.stateFile)

      if (!Files.exists(file)) {
        return AppState(
          quarantine,
          history
        )
      }

      val lines =
        Files.readAllLines(
          file,
          StandardCharsets.UTF_8
        )

      val iterator =
        lines.iterator()

      while (iterator.hasNext) {

        val line =
          iterator.next()

        if (line.trim.nonEmpty) {

          try {
            val parts =
              line.split("\\|", -1)

            parts(0) match {

              case "QUARANTINE" =>
                if (
                  parts.length >= 14
                ) {
                  quarantine =
                    quarantine :+
                      stringToQuarantine(
                        parts
                      )
                }

              case "HISTORY" =>
                if (
                  parts.length >= 7
                ) {
                  history =
                    history :+
                      stringToHistory(
                        parts
                      )
                }

              case _ =>
            }

          } catch {
            case e: Exception =>
              log(
                "Ошибка state: " +
                  e.getMessage
              )
          }
        }
      }

    } catch {
      case e: Exception =>
        println(
          "Не удалось загрузить state: " +
            e.getMessage
        )
    }

    AppState(
      quarantine,
      history
    )
  }


  def showMainMenu(): Unit = {
    println()
    println("Главное меню")
    println("1 - Точки поиска")
    println("2 - Сканирование")
    println("3 - Карантин")
    println("4 - История")
    println("5 - Отчет")
    println("6 - Правила и профили")
    println("7 - Перезагрузить config")
    println("0 - Выход")
    print("Выбор: ")
  }


  def showRoots(
                 roots: List[SearchRoot]
               ): Unit = {

    if (roots.isEmpty) {
      println("Точек поиска нет")
      return
    }

    var number = 1

    roots.foreach { root =>
      println()
      println(
        number + ") " + root.name
      )

      println(
        "id: " + root.id
      )

      println(
        "path: " + root.path
      )

      println(
        "profile: " + root.profile
      )

      println(
        "depth: " + root.maxDepth
      )

      println(
        "enabled: " + root.enabled
      )

      if (
        root.exclusions.nonEmpty
      ) {
        println(
          "Исключения: " +
            root.exclusions
              .mkString(", ")
        )
      }

      number += 1
    }
  }


  def addRoot(
               roots: List[SearchRoot],
               config: AppConfig
             ): List[SearchRoot] = {

    println()
    println("Добавление точки")

    print("id: ")
    val id =
      scala.io.StdIn
        .readLine()
        .trim

    if (id.isEmpty) {
      println("Пустой id")
      return roots
    }

    if (
      roots.exists(
        root =>
          root.id == id
      )
    ) {
      println(
        "Такой id уже есть"
      )

      return roots
    }

    print("Название: ")
    val name =
      scala.io.StdIn
        .readLine()
        .trim

    if (name.isEmpty) {
      println(
        "Пустое название"
      )

      return roots
    }

    print("Путь: ")
    val pathText =
      scala.io.StdIn
        .readLine()
        .trim

    try {
      val path =
        Paths.get(pathText)

      if (!Files.exists(path)) {
        println(
          "Путь не существует"
        )

        return roots
      }

      if (
        !Files.isDirectory(path)
      ) {
        println(
          "Это не каталог"
        )

        return roots
      }

      if (
        !Files.isReadable(path)
      ) {
        println(
          "Нет доступа к каталогу"
        )

        return roots
      }

      if (
        isDangerousRoot(
          path,
          config.quarantineDirectory
        )
      ) {
        println(
          "Этот каталог использовать нельзя"
        )

        return roots
      }

    } catch {
      case _: Exception =>
        println("Неверный путь")
        return roots
    }

    println("Профили:")

    config.profiles.foreach {
      profile =>
        println(
          "- " + profile.name
        )
    }

    print("Профиль: ")

    val profile =
      scala.io.StdIn
        .readLine()
        .trim

    if (
      !config.profiles.exists(
        item =>
          item.name == profile
      )
    ) {
      println(
        "Такого профиля нет"
      )

      return roots
    }

    val depth =
      readDepth(
        config.maximumScanDepth
      )

    val root =
      SearchRoot(
        id,
        name,
        pathText,
        profile,
        depth,
        true,
        List.empty[String]
      )

    println("Добавлено")

    roots :+ root
  }


  def editRoot(
                roots: List[SearchRoot],
                config: AppConfig
              ): List[SearchRoot] = {

    if (roots.isEmpty) {
      println("Точек нет")
      return roots
    }

    showRoots(roots)

    print("id точки: ")

    val id =
      scala.io.StdIn
        .readLine()
        .trim

    if (
      !roots.exists(
        root =>
          root.id == id
      )
    ) {
      println("Не найдено")
      return roots
    }

    print("Новое название: ")

    val name =
      scala.io.StdIn
        .readLine()
        .trim

    print("Новый путь: ")

    val pathText =
      scala.io.StdIn
        .readLine()
        .trim

    try {
      val path =
        Paths.get(pathText)

      if (
        !Files.exists(path) ||
          !Files.isDirectory(path) ||
          !Files.isReadable(path)
      ) {
        println(
          "Неверный каталог"
        )

        return roots
      }

      if (
        isDangerousRoot(
          path,
          config.quarantineDirectory
        )
      ) {
        println(
          "Этот каталог использовать нельзя"
        )

        return roots
      }

    } catch {
      case _: Exception =>
        println("Неверный путь")
        return roots
    }

    println("Профили:")

    config.profiles.foreach {
      profile =>
        println(
          "- " + profile.name
        )
    }

    print("Профиль: ")

    val profile =
      scala.io.StdIn
        .readLine()
        .trim

    if (
      !config.profiles.exists(
        item =>
          item.name == profile
      )
    ) {
      println(
        "Нет такого профиля"
      )

      return roots
    }

    val depth =
      readDepth(
        config.maximumScanDepth
      )

    val result =
      roots.map { root =>

        if (root.id == id) {
          root.copy(
            name = name,
            path = pathText,
            profile = profile,
            maxDepth = depth
          )
        } else {
          root
        }
      }

    println("Изменено")

    result
  }


  def removeRoot(
                  roots: List[SearchRoot]
                ): List[SearchRoot] = {

    if (roots.isEmpty) {
      println("Точек нет")
      return roots
    }

    showRoots(roots)

    print("id точки: ")

    val id =
      scala.io.StdIn
        .readLine()
        .trim

    if (
      !roots.exists(
        root =>
          root.id == id
      )
    ) {
      println("Не найдено")
      return roots
    }

    println("Удалено")

    roots.filterNot(
      root =>
        root.id == id
    )
  }


  def rootsMenu(
                 roots: List[SearchRoot],
                 config: AppConfig
               ): List[SearchRoot] = {

    var currentRoots =
      roots

    var running = true

    while (running) {
      println()
      println("Точки поиска")
      println("1 - Показать")
      println("2 - Добавить")
      println("3 - Изменить")
      println("4 - Удалить")
      println("0 - Назад")
      print("Выбор: ")

      val command =
        scala.io.StdIn
          .readLine()
          .trim

      command match {

        case "1" =>
          showRoots(
            currentRoots
          )

        case "2" =>
          currentRoots =
            addRoot(
              currentRoots,
              config
            )

        case "3" =>
          currentRoots =
            editRoot(
              currentRoots,
              config
            )

        case "4" =>
          currentRoots =
            removeRoot(
              currentRoots
            )

        case "0" =>
          running = false

        case _ =>
          println("Неверный пункт")
      }
    }

    currentRoots
  }


  def showProfiles(
                    profiles: List[CleanupProfile]
                  ): Unit = {

    println()
    println("Профили")

    profiles.foreach {
      profile =>

        println()
        println(profile.name)

        profile.categories.foreach {
          category =>
            println(
              "  " + category
            )
        }
    }
  }


  def showRules(
                 rules: List[CleanupRule]
               ): Unit = {

    println()
    println("Правила")

    rules.foreach { rule =>
      println()
      println("id: " + rule.id)
      println(
        "Описание: " +
          rule.description
      )
      println(
        "Категория: " +
          rule.category
      )
      println(
        "Тип: " +
          rule.targetType
      )
      println(
        "Возраст: " +
          rule.minimumAgeHours +
          " ч."
      )
      println(
        "Хранение: " +
          rule.retentionDays +
          " дней"
      )
      println(
        "Приоритет: " +
          rule.priority
      )
      println(
        "enabled: " +
          rule.enabled
      )

      if (
        rule.extensions.nonEmpty
      ) {
        println(
          "Расширения: " +
            rule.extensions
              .mkString(", ")
        )
      }

      if (
        rule.exactNames.nonEmpty
      ) {
        println(
          "Имена: " +
            rule.exactNames
              .mkString(", ")
        )
      }
    }
  }


  def isOldEnough(
                   path: Path,
                   hours: Long
                 ): Boolean = {

    if (hours <= 0)
      return true

    try {
      val modified =
        Files
          .getLastModifiedTime(path)
          .toMillis

      val age =
        System.currentTimeMillis() -
          modified

      val minimum =
        hours *
          60L *
          60L *
          1000L

      age >= minimum

    } catch {
      case _: Exception =>
        false
    }
  }


  def hasProjectMarker(
                        directory: Path
                      ): Boolean = {

    try {
      val parent =
        directory.getParent

      if (parent == null)
        return false

      val markers =
        List(
          "build.sbt",
          "pom.xml",
          "build.gradle",
          "build.gradle.kts",
          "package.json"
        )

      if (
        markers.exists(
          marker =>
            Files.exists(
              parent.resolve(marker)
            )
        )
      ) {
        return true
      }

      val stream =
        Files.list(parent)

      try {
        val iterator =
          stream.iterator()

        while (iterator.hasNext) {
          val child =
            iterator.next()

          val name =
            child
              .getFileName
              .toString
              .toLowerCase

          if (
            name.endsWith(
              ".csproj"
            ) ||
              name.endsWith(
                ".fsproj"
              )
          ) {
            return true
          }
        }
      } finally {
        stream.close()
      }

      false

    } catch {
      case _: Exception =>
        false
    }
  }


  def matchesRule(
                   path: Path,
                   rule: CleanupRule
                 ): Boolean = {

    try {
      if (!rule.enabled)
        return false

      if (
        rule.targetType == "file" &&
          !Files.isRegularFile(path)
      )
        return false

      if (
        rule.targetType == "directory" &&
          !Files.isDirectory(path)
      )
        return false

      if (
        !isOldEnough(
          path,
          rule.minimumAgeHours
        )
      )
        return false

      val name =
        path
          .getFileName
          .toString
          .toLowerCase

      val extensionMatches =
        rule.extensions.exists(
          extension =>
            name.endsWith(
              extension.toLowerCase
            )
        )

      val nameMatches =
        rule.exactNames.exists(
          exactName =>
            name ==
              exactName.toLowerCase
        )

      if (
        !extensionMatches &&
          !nameMatches
      )
        return false

      if (
        rule.category ==
          "build-output" &&
          rule.targetType ==
            "directory" &&
          !hasProjectMarker(path)
      )
        return false

      true

    } catch {
      case _: Exception =>
        false
    }
  }


  def isRuleAllowedByProfile(
                              rule: CleanupRule,
                              profileName: String,
                              profiles: List[CleanupProfile]
                            ): Boolean = {

    var allowed = false

    profiles.foreach { profile =>

      if (
        profile.name ==
          profileName &&
          profile.categories.contains(
            rule.category
          )
      ) {
        allowed = true
      }
    }

    allowed
  }


  def findMatchingRule(
                        path: Path,
                        root: SearchRoot,
                        rules: List[CleanupRule],
                        profiles: List[CleanupProfile]
                      ): CleanupRule = {

    var result:
      CleanupRule =
      null

    rules.foreach { rule =>

      if (
        isRuleAllowedByProfile(
          rule,
          root.profile,
          profiles
        ) &&
          matchesRule(
            path,
            rule
          )
      ) {

        if (
          result == null ||
            rule.priority >
              result.priority
        ) {
          result = rule
        }
      }
    }

    result
  }


  def isExcluded(
                  path: Path,
                  root: SearchRoot
                ): Boolean = {

    try {
      val pathText =
        path
          .toAbsolutePath
          .normalize()
          .toString
          .toLowerCase

      var excluded = false

      root.exclusions.foreach {
        exclusion =>

          if (
            pathText.contains(
              exclusion.toLowerCase
            )
          ) {
            excluded = true
          }
      }

      excluded

    } catch {
      case _: Exception =>
        true
    }
  }


  def isProtected(
                   path: Path,
                   root: SearchRoot,
                   config: AppConfig
                 ): Boolean = {

    try {
      val current =
        path
          .toAbsolutePath
          .normalize()

      val rootPath =
        Paths
          .get(root.path)
          .toAbsolutePath
          .normalize()

      val home =
        Paths
          .get(
            System.getProperty(
              "user.home"
            )
          )
          .toAbsolutePath
          .normalize()

      val quarantine =
        Paths
          .get(
            config.quarantineDirectory
          )
          .toAbsolutePath
          .normalize()

      val systemRoot =
        current.getRoot

      if (current == rootPath)
        return true

      if (current == home)
        return true

      if (current == systemRoot)
        return true

      if (
        !current.startsWith(
          rootPath
        )
      )
        return true

      if (
        current == quarantine ||
          current.startsWith(
            quarantine
          )
      )
        return true

      false

    } catch {
      case _: Exception =>
        true
    }
  }


  def isSymbolicLinkAllowed(
                             path: Path,
                             root: SearchRoot,
                             followLinks: Boolean
                           ): Boolean = {

    try {
      if (
        !Files.isSymbolicLink(path)
      )
        return true

      if (!followLinks)
        return false

      val rootReal =
        Paths
          .get(root.path)
          .toRealPath()

      val targetReal =
        path.toRealPath()

      targetReal.startsWith(
        rootReal
      )

    } catch {
      case _: Exception =>
        false
    }
  }


  def calculateSize(
                     path: Path
                   ): Long = {

    try {
      if (
        Files.isRegularFile(path)
      ) {
        return Files.size(path)
      }

      if (
        !Files.isDirectory(path)
      ) {
        return 0L
      }

      var total = 0L

      val stream =
        Files.walk(path)

      try {
        val iterator =
          stream.iterator()

        while (iterator.hasNext) {
          val current =
            iterator.next()

          try {
            if (
              Files.isRegularFile(
                current
              )
            ) {
              total +=
                Files.size(current)
            }
          } catch {
            case _: Exception =>
          }
        }
      } finally {
        stream.close()
      }

      total

    } catch {
      case _: Exception =>
        0L
    }
  }


  def createCandidate(
                       path: Path,
                       rule: CleanupRule,
                       root: SearchRoot
                     ): Candidate = {

    var modified = 0L

    try {
      modified =
        Files
          .getLastModifiedTime(path)
          .toMillis
    } catch {
      case _: Exception =>
    }

    val absolute =
      path
        .toAbsolutePath
        .normalize()

    val rootPath =
      Paths
        .get(root.path)
        .toAbsolutePath
        .normalize()

    var relative =
      absolute.toString

    try {
      relative =
        rootPath
          .relativize(absolute)
          .toString
    } catch {
      case _: Exception =>
    }

    val objectType =
      if (
        Files.isDirectory(path)
      ) {
        "directory"
      } else {
        "file"
      }

    Candidate(
      root.id,
      absolute.toString,
      relative,
      objectType,
      calculateSize(path),
      rule.category,
      rule.id,
      rule.description,
      rule.retentionDays,
      modified
    )
  }


  def scanDirectory(
                     root: SearchRoot,
                     config: AppConfig
                   ): ScanReport = {

    println()
    println(
      "Сканирование " +
        root.path
    )

    var checked = 0
    var errors = 0

    var candidates =
      List.empty[Candidate]

    try {
      val start =
        Paths.get(root.path)

      val stream =
        if (
          config.followSymbolicLinks
        ) {
          Files.walk(
            start,
            root.maxDepth,
            FileVisitOption.FOLLOW_LINKS
          )
        } else {
          Files.walk(
            start,
            root.maxDepth
          )
        }

      try {
        val iterator =
          stream.iterator()

        while (iterator.hasNext) {

          val current =
            iterator.next()

          checked += 1

          if (
            checked % 500 == 0
          ) {
            println(
              "Проверено: " +
                checked
            )
          }

          try {
            if (
              !isExcluded(
                current,
                root
              ) &&
                !isProtected(
                  current,
                  root,
                  config
                ) &&
                isSymbolicLinkAllowed(
                  current,
                  root,
                  config.followSymbolicLinks
                )
            ) {

              val rule =
                findMatchingRule(
                  current,
                  root,
                  config.rules,
                  config.profiles
                )

              if (rule != null) {
                candidates =
                  candidates :+
                    createCandidate(
                      current,
                      rule,
                      root
                    )
              }
            }
          } catch {
            case e: Exception =>
              errors += 1

              log(
                "Ошибка файла " +
                  current +
                  ": " +
                  e.getMessage
              )
          }
        }
      } finally {
        stream.close()
      }

    } catch {
      case e: Exception =>
        errors += 1

        println(
          "Ошибка сканирования: " +
            e.getMessage
        )
    }

    println(
      "Проверено: " +
        checked
    )

    println(
      "Найдено: " +
        candidates.size
    )

    ScanReport(
      root.id,
      root.path,
      root.profile,
      checked,
      candidates,
      errors
    )
  }


  def normalizePath(
                     text: String
                   ): String = {

    try {
      Paths
        .get(text)
        .toAbsolutePath
        .normalize()
        .toString
    } catch {
      case _: Exception =>
        text
    }
  }


  def removeDuplicateCandidates(
                                 candidates: List[Candidate]
                               ): List[Candidate] = {

    var result =
      List.empty[Candidate]

    candidates.foreach {
      candidate =>

        val exists =
          result.exists(
            current =>
              normalizePath(
                current.path
              ) ==
                normalizePath(
                  candidate.path
                )
          )

        if (!exists) {
          result =
            result :+ candidate
        }
    }

    result
  }


  def showOverlappingRoots(
                            roots: List[SearchRoot]
                          ): Unit = {

    var i = 0

    while (i < roots.size) {

      var j = i + 1

      while (j < roots.size) {

        try {
          val first =
            Paths
              .get(roots(i).path)
              .toAbsolutePath
              .normalize()

          val second =
            Paths
              .get(roots(j).path)
              .toAbsolutePath
              .normalize()

          if (
            first.startsWith(second) ||
              second.startsWith(first)
          ) {
            println(
              "Пересекаются точки " +
                roots(i).id +
                " и " +
                roots(j).id
            )
          }

        } catch {
          case _: Exception =>
        }

        j += 1
      }

      i += 1
    }
  }


  def getAgeHours(
                   lastModified: Long
                 ): Long = {

    if (lastModified <= 0)
      return 0

    (
      System.currentTimeMillis() -
        lastModified
      ) /
      (
        60L *
          60L *
          1000L
        )
  }


  def showCandidates(
                      candidates: List[Candidate]
                    ): Unit = {

    if (candidates.isEmpty) {
      println("Ничего не найдено")
      return
    }

    var number = 1

    candidates.foreach {
      candidate =>

        println()
        println(
          number +
            ") " +
            candidate.path
        )

        println(
          "Размер: " +
            formatSize(
              candidate.size
            )
        )

        println(
          "Категория: " +
            candidate.category
        )

        println(
          "Правило: " +
            candidate.ruleId
        )

        println(
          "Причина: " +
            candidate.reason
        )

        number += 1
    }
  }


  def selectCandidate(
                       candidates: List[Candidate],
                       selected: List[Candidate]
                     ): List[Candidate] = {

    if (candidates.isEmpty) {
      println("Нет кандидатов")
      return selected
    }

    showCandidates(candidates)

    val number =
      readInt("Номер: ")

    if (
      number < 1 ||
        number > candidates.size
    ) {
      println("Нет такого номера")
      return selected
    }

    val candidate =
      candidates(number - 1)

    if (
      selected.exists(
        item =>
          item.path ==
            candidate.path
      )
    ) {
      println("Уже выбран")
      return selected
    }

    selected :+ candidate
  }


  def selectAll(
                 candidates: List[Candidate]
               ): List[Candidate] = {

    println(
      "Выбрано: " +
        candidates.size
    )

    candidates
  }


  def selectByCategory(
                        candidates: List[Candidate]
                      ): List[Candidate] = {

    print("Категория: ")

    val category =
      scala.io.StdIn
        .readLine()
        .trim

    val result =
      candidates.filter(
        candidate =>
          candidate.category ==
            category
      )

    println(
      "Выбрано: " +
        result.size
    )

    result
  }


  def selectByRule(
                    candidates: List[Candidate]
                  ): List[Candidate] = {

    print("id правила: ")

    val id =
      scala.io.StdIn
        .readLine()
        .trim

    val result =
      candidates.filter(
        candidate =>
          candidate.ruleId == id
      )

    println(
      "Выбрано: " +
        result.size
    )

    result
  }


  def showSelected(
                    selected: List[Candidate]
                  ): Unit = {

    if (selected.isEmpty) {
      println("Ничего не выбрано")
      return
    }

    var number = 1

    selected.foreach {
      candidate =>

        println(
          number +
            ") " +
            candidate.path +
            " (" +
            formatSize(
              candidate.size
            ) +
            ")"
        )

        number += 1
    }
  }


  def showQuarantinePlan(
                          selected: List[Candidate]
                        ): Unit = {

    if (selected.isEmpty) {
      println("Ничего не выбрано")
      return
    }

    var total = 0L

    selected.foreach {
      candidate =>
        total += candidate.size
    }

    println(
      "Объектов: " +
        selected.size
    )

    println(
      "Размер: " +
        formatSize(total)
    )

    selected.foreach {
      candidate =>
        println(candidate.path)
    }
  }


  def scanMenu(
                roots: List[SearchRoot],
                state: ScanState,
                config: AppConfig
              ): ScanState = {

    var candidates =
      state.candidates

    var selected =
      state.selected

    var reports =
      state.reports

    var running = true

    while (running) {

      println()
      println("Сканирование")
      println("1 - Начать сканирование")
      println("2 - Показать результаты")
      println("3 - Выбрать объект")
      println("4 - Выбрать все")
      println("5 - Выбрать по категории")
      println("6 - Выбрать по правилу")
      println("7 - Показать выбранные")
      println("8 - Показать план")
      println("9 - Сбросить выбор")
      println("0 - Назад")
      print("Выбор: ")

      val command =
        scala.io.StdIn
          .readLine()
          .trim

      command match {

        case "1" =>
          if (roots.isEmpty) {
            println(
              "Сначала добавьте точку поиска"
            )
          } else {

            candidates =
              List.empty[Candidate]

            selected =
              List.empty[Candidate]

            reports =
              List.empty[ScanReport]

            showOverlappingRoots(
              roots
            )

            roots.foreach { root =>

              if (root.enabled) {
                val report =
                  scanDirectory(
                    root,
                    config
                  )

                reports =
                  reports :+ report

                candidates =
                  candidates ++
                    report.candidates
              }
            }

            candidates =
              removeDuplicateCandidates(
                candidates
              )

            println(
              "Сканирование закончено"
            )

            println(
              "Найдено: " +
                candidates.size
            )
          }

        case "2" =>
          showCandidates(
            candidates
          )

        case "3" =>
          selected =
            selectCandidate(
              candidates,
              selected
            )

        case "4" =>
          selected =
            selectAll(candidates)

        case "5" =>
          selected =
            selectByCategory(
              candidates
            )

        case "6" =>
          selected =
            selectByRule(
              candidates
            )

        case "7" =>
          showSelected(selected)

        case "8" =>
          showQuarantinePlan(
            selected
          )

        case "9" =>
          selected =
            List.empty[Candidate]

          println(
            "Выбор сброшен"
          )

        case "0" =>
          running = false

        case _ =>
          println("Неверный пункт")
      }
    }

    ScanState(
      candidates,
      selected,
      reports
    )
  }


  def findRootById(
                    roots: List[SearchRoot],
                    id: String
                  ): SearchRoot = {

    var result:
      SearchRoot =
      null

    roots.foreach { root =>
      if (root.id == id)
        result = root
    }

    result
  }


  def recheckCandidate(
                        candidate: Candidate,
                        config: AppConfig
                      ): Boolean = {

    try {
      val path =
        Paths.get(
          candidate.path
        )

      if (!Files.exists(path)) {
        println(
          "Файл уже отсутствует"
        )

        return false
      }

      if (
        candidate.objectType ==
          "file" &&
          !Files.isRegularFile(path)
      )
        return false

      if (
        candidate.objectType ==
          "directory" &&
          !Files.isDirectory(path)
      )
        return false

      if (
        calculateSize(path) !=
          candidate.size
      ) {
        println(
          "Размер изменился: " +
            candidate.path
        )

        return false
      }

      val modified =
        Files
          .getLastModifiedTime(path)
          .toMillis

      if (
        modified !=
          candidate.lastModified
      ) {
        println(
          "Объект изменился"
        )

        return false
      }

      val root =
        findRootById(
          config.roots,
          candidate.rootId
        )

      if (root == null)
        return false

      if (
        isExcluded(path, root) ||
          isProtected(
            path,
            root,
            config
          )
      )
        return false

      val rule =
        findMatchingRule(
          path,
          root,
          config.rules,
          config.profiles
        )

      if (rule == null)
        return false

      rule.id ==
        candidate.ruleId

    } catch {
      case e: Exception =>
        println(
          "Ошибка проверки: " +
            e.getMessage
        )

        false
    }
  }


  def getQuarantineDirectory(
                              config: AppConfig
                            ): Path = {
    Paths.get(
      config.quarantineDirectory
    )
  }


  def createQuarantineDirectory(
                                 config: AppConfig
                               ): Boolean = {

    try {
      val directory =
        getQuarantineDirectory(
          config
        )

      if (
        !Files.exists(directory)
      ) {
        Files.createDirectories(
          directory
        )
      }

      true

    } catch {
      case e: Exception =>
        println(
          "Не удалось создать карантин: " +
            e.getMessage
        )

        false
    }
  }


  def generateQuarantineId(
                            quarantine: List[QuarantineEntry],
                            config: AppConfig
                          ): String = {

    var max = 0

    quarantine.foreach { entry =>
      try {
        val number =
          entry.id
            .replace("Q-", "")
            .toInt

        if (number > max)
          max = number

      } catch {
        case _: Exception =>
      }
    }

    var next = max + 1

    var id =
      f"Q-$next%06d"

    while (
      Files.exists(
        getQuarantineDirectory(
          config
        ).resolve(id)
      )
    ) {
      next += 1
      id =
        f"Q-$next%06d"
    }

    id
  }


  def calculateDeleteAfter(
                            movedAt: Long,
                            days: Int
                          ): Long = {

    movedAt +
      days.toLong *
        24L *
        60L *
        60L *
        1000L
  }


  def deleteParentIfEmpty(
                           path: Path
                         ): Unit = {

    try {
      val parent =
        path.getParent

      if (
        parent != null &&
          Files.exists(parent) &&
          Files.isDirectory(parent)
      ) {
        val stream =
          Files.list(parent)

        try {
          if (
            !stream
              .iterator()
              .hasNext
          ) {
            Files.delete(parent)
          }
        } finally {
          stream.close()
        }
      }
    } catch {
      case _: Exception =>
    }
  }


  def moveToQuarantine(
                        candidate: Candidate,
                        quarantine: List[QuarantineEntry],
                        config: AppConfig
                      ): List[QuarantineEntry] = {

    if (
      !recheckCandidate(
        candidate,
        config
      )
    ) {
      println(
        "Объект пропущен"
      )

      return quarantine
    }

    if (
      !createQuarantineDirectory(
        config
      )
    ) {
      return quarantine
    }

    try {
      val source =
        Paths.get(candidate.path)

      val id =
        generateQuarantineId(
          quarantine,
          config
        )

      val directory =
        getQuarantineDirectory(
          config
        ).resolve(id)

      Files.createDirectories(
        directory
      )

      val name =
        source
          .getFileName
          .toString

      val destination =
        directory.resolve(name)

      val movedAt =
        System.currentTimeMillis()

      val deleteAfter =
        calculateDeleteAfter(
          movedAt,
          candidate.retentionDays
        )

      Files.move(
        source,
        destination
      )

      if (
        !Files.exists(destination) ||
          Files.exists(source)
      ) {
        println(
          "Ошибка перемещения"
        )

        return quarantine
      }

      val entry =
        QuarantineEntry(
          id,
          source
            .toAbsolutePath
            .toString,
          destination
            .toAbsolutePath
            .toString,
          candidate.rootId,
          name,
          candidate.objectType,
          candidate.size,
          movedAt,
          candidate.retentionDays,
          deleteAfter,
          candidate.ruleId,
          candidate.category,
          "waiting"
        )

      println(
        "Добавлен в карантин: " +
          id
      )

      quarantine :+ entry

    } catch {
      case e: Exception =>
        println(
          "Ошибка перемещения: " +
            e.getMessage
        )

        quarantine
    }
  }


  def quarantineSelected(
                          selected: List[Candidate],
                          quarantine: List[QuarantineEntry],
                          config: AppConfig
                        ): List[QuarantineEntry] = {

    if (selected.isEmpty) {
      println(
        "Ничего не выбрано"
      )

      return quarantine
    }

    showQuarantinePlan(
      selected
    )

    if (
      !askConfirmation(
        "Переместить в карантин?"
      )
    ) {
      println("Отмена")
      return quarantine
    }

    var current =
      quarantine

    var success = 0
    var errors = 0

    selected.foreach {
      candidate =>

        val oldSize =
          current.size

        current =
          moveToQuarantine(
            candidate,
            current,
            config
          )

        if (
          current.size >
            oldSize
        ) {
          success += 1
        } else {
          errors += 1
        }
    }

    println(
      "Перемещено: " +
        success
    )

    println(
      "Ошибок: " +
        errors
    )

    current
  }


  def showQuarantine(
                      quarantine: List[QuarantineEntry]
                    ): Unit = {

    if (quarantine.isEmpty) {
      println("Карантин пуст")
      return
    }

    quarantine.foreach { entry =>
      println()
      println(
        entry.id +
          " - " +
          entry.name
      )

      println(
        "Исходный путь: " +
          entry.originalPath
      )

      println(
        "Размер: " +
          formatSize(entry.size)
      )

      println(
        "Добавлен: " +
          formatDateTime(
            entry.movedAt
          )
      )

      println(
        "Удаление после: " +
          formatDateTime(
            entry.deleteAfter
          )
      )

      println(
        "Статус: " +
          entry.status
      )
    }
  }


  def findQuarantineEntry(
                           quarantine: List[QuarantineEntry],
                           id: String
                         ): QuarantineEntry = {

    var result:
      QuarantineEntry =
      null

    quarantine.foreach { entry =>
      if (entry.id == id)
        result = entry
    }

    result
  }


  def hasEnoughSpace(
                      directory: Path,
                      requiredSize: Long
                    ): Boolean = {

    try {
      val store =
        Files.getFileStore(
          directory
        )

      store.getUsableSpace >=
        requiredSize
    } catch {
      case _: Exception =>
        false
    }
  }


  def resolveRestoreConflict(
                              entry: QuarantineEntry
                            ): Path = {

    val original =
      Paths.get(
        entry.originalPath
      )

    println()
    println(
      "По исходному пути уже есть объект"
    )

    println(
      "1 - Другое имя"
    )

    println(
      "2 - Другой каталог"
    )

    println(
      "3 - Заменить"
    )

    println(
      "0 - Отмена"
    )

    print("Выбор: ")

    val command =
      scala.io.StdIn
        .readLine()
        .trim

    command match {

      case "1" =>
        print("Новое имя: ")

        val name =
          scala.io.StdIn
            .readLine()
            .trim

        if (name.isEmpty) {
          null
        } else {
          original
            .getParent
            .resolve(name)
        }

      case "2" =>
        print("Каталог: ")

        val text =
          scala.io.StdIn
            .readLine()
            .trim

        try {
          val directory =
            Paths.get(text)

          if (
            Files.exists(directory) &&
              Files.isDirectory(directory) &&
              Files.isWritable(directory)
          ) {
            directory.resolve(
              entry.name
            )
          } else {
            println(
              "Неверный каталог"
            )

            null
          }

        } catch {
          case _: Exception =>
            null
        }

      case "3" =>
        if (
          !askConfirmation(
            "Заменить объект?"
          )
        ) {
          null
        } else {
          try {
            if (
              Files.isDirectory(
                original
              )
            ) {
              println(
                "Каталог заменить нельзя"
              )

              null
            } else {
              Files.delete(original)
              original
            }
          } catch {
            case e: Exception =>
              println(
                "Ошибка: " +
                  e.getMessage
              )

              null
          }
        }

      case _ =>
        null
    }
  }


  def restoreEntry(
                    entry: QuarantineEntry
                  ): Boolean = {

    try {
      val source =
        Paths.get(
          entry.quarantinePath
        )

      val original =
        Paths.get(
          entry.originalPath
        )

      if (!Files.exists(source)) {
        println(
          "Файл в карантине не найден"
        )

        return false
      }

      var destination =
        original

      if (
        Files.exists(original)
      ) {
        destination =
          resolveRestoreConflict(
            entry
          )

        if (
          destination == null
        ) {
          println("Отмена")
          return false
        }
      }

      val parent =
        destination.getParent

      if (
        parent == null ||
          !Files.exists(parent) ||
          !Files.isDirectory(parent) ||
          !Files.isWritable(parent)
      ) {
        println(
          "Каталог недоступен"
        )

        return false
      }

      if (
        !hasEnoughSpace(
          parent,
          entry.size
        )
      ) {
        println(
          "Недостаточно места"
        )

        return false
      }

      if (
        Files.exists(destination)
      ) {
        println(
          "Этот путь уже занят"
        )

        return false
      }

      Files.move(
        source,
        destination
      )

      if (
        !Files.exists(destination)
      ) {
        return false
      }

      deleteParentIfEmpty(
        source
      )

      println(
        "Восстановлено: " +
          destination
      )

      true

    } catch {
      case e: Exception =>
        println(
          "Ошибка восстановления: " +
            e.getMessage
        )

        false
    }
  }


  def restoreFromQuarantine(
                             quarantine: List[QuarantineEntry]
                           ): List[QuarantineEntry] = {

    if (quarantine.isEmpty) {
      println("Карантин пуст")
      return quarantine
    }

    showQuarantine(
      quarantine
    )

    print("id: ")

    val id =
      scala.io.StdIn
        .readLine()
        .trim

    val entry =
      findQuarantineEntry(
        quarantine,
        id
      )

    if (entry == null) {
      println("Не найдено")
      return quarantine
    }

    if (restoreEntry(entry)) {
      quarantine.filterNot(
        item =>
          item.id == id
      )
    } else {
      quarantine
    }
  }


  def isExpired(
                 entry: QuarantineEntry
               ): Boolean = {

    System.currentTimeMillis() >=
      entry.deleteAfter
  }


  def getExpiredEntries(
                         quarantine: List[QuarantineEntry]
                       ): List[QuarantineEntry] = {

    quarantine.filter(
      entry =>
        isExpired(entry)
    )
  }


  def showExpired(
                   quarantine: List[QuarantineEntry]
                 ): Unit = {

    val expired =
      getExpiredEntries(
        quarantine
      )

    if (expired.isEmpty) {
      println(
        "Просроченных объектов нет"
      )

      return
    }

    var total = 0L

    expired.foreach { entry =>
      total += entry.size
    }

    println(
      "Просрочено: " +
        expired.size
    )

    println(
      "Размер: " +
        formatSize(total)
    )

    expired.foreach { entry =>
      println(
        entry.id +
          " - " +
          entry.name
      )
    }
  }


  def deleteRecursively(
                         path: Path
                       ): Boolean = {

    if (!Files.exists(path))
      return true

    try {
      if (
        Files.isDirectory(path)
      ) {
        val stream =
          Files.list(path)

        try {
          val iterator =
            stream.iterator()

          while (iterator.hasNext) {
            val child =
              iterator.next()

            if (
              !deleteRecursively(
                child
              )
            ) {
              return false
            }
          }

        } finally {
          stream.close()
        }
      }

      Files.delete(path)

      true

    } catch {
      case e: Exception =>
        println(
          "Ошибка удаления: " +
            e.getMessage
        )

        false
    }
  }


  def permanentlyDelete(
                         entry: QuarantineEntry
                       ): Boolean = {

    val path =
      Paths.get(
        entry.quarantinePath
      )

    if (
      !deleteRecursively(path)
    ) {
      return false
    }

    deleteParentIfEmpty(path)

    println(
      "Удалено: " +
        entry.id
    )

    true
  }


  def purgeExpired(
                    quarantine: List[QuarantineEntry]
                  ): List[QuarantineEntry] = {

    val expired =
      getExpiredEntries(
        quarantine
      )

    if (expired.isEmpty) {
      println(
        "Просроченных объектов нет"
      )

      return quarantine
    }

    showExpired(quarantine)

    println(
      "После удаления восстановить файлы нельзя"
    )

    if (
      !askConfirmation(
        "Удалить все?"
      )
    ) {
      return quarantine
    }

    var current =
      quarantine

    expired.foreach { entry =>

      if (
        permanentlyDelete(entry)
      ) {
        current =
          current.filterNot(
            item =>
              item.id ==
                entry.id
          )
      }
    }

    current
  }


  def purgeOneExpired(
                       quarantine: List[QuarantineEntry]
                     ): List[QuarantineEntry] = {

    val expired =
      getExpiredEntries(
        quarantine
      )

    if (expired.isEmpty) {
      println(
        "Просроченных объектов нет"
      )

      return quarantine
    }

    showExpired(quarantine)

    print("id: ")

    val id =
      scala.io.StdIn
        .readLine()
        .trim

    val entry =
      findQuarantineEntry(
        expired,
        id
      )

    if (entry == null) {
      println("Не найдено")
      return quarantine
    }

    if (
      !askConfirmation(
        "Удалить окончательно?"
      )
    ) {
      return quarantine
    }

    if (
      permanentlyDelete(entry)
    ) {
      quarantine.filterNot(
        item =>
          item.id ==
            entry.id
      )
    } else {
      quarantine
    }
  }


  def extendRetention(
                       quarantine: List[QuarantineEntry]
                     ): List[QuarantineEntry] = {

    if (quarantine.isEmpty) {
      println("Карантин пуст")
      return quarantine
    }

    showQuarantine(
      quarantine
    )

    print("id: ")

    val id =
      scala.io.StdIn
        .readLine()
        .trim

    val entry =
      findQuarantineEntry(
        quarantine,
        id
      )

    if (entry == null) {
      println("Не найдено")
      return quarantine
    }

    val days =
      readInt(
        "Добавить дней: "
      )

    if (days <= 0) {
      println(
        "Число должно быть больше нуля"
      )

      return quarantine
    }

    val millis =
      days.toLong *
        24L *
        60L *
        60L *
        1000L

    val result =
      quarantine.map { item =>

        if (item.id == id) {
          item.copy(
            retentionDays =
              item.retentionDays +
                days,

            deleteAfter =
              item.deleteAfter +
                millis
          )
        } else {
          item
        }
      }

    println("Срок изменен")

    result
  }


  def generateHistoryId(
                         history: List[HistoryEntry]
                       ): String = {

    var max = 0

    history.foreach { entry =>
      try {
        val number =
          entry.id
            .replace("H-", "")
            .toInt

        if (number > max)
          max = number
      } catch {
        case _: Exception =>
      }
    }

    val next =
      max + 1

    f"H-$next%06d"
  }


  def addHistory(
                  history: List[HistoryEntry],
                  operation: String,
                  target: String,
                  status: String,
                  details: String
                ): List[HistoryEntry] = {

    history :+
      HistoryEntry(
        generateHistoryId(history),
        System.currentTimeMillis(),
        operation,
        target,
        status,
        details
      )
  }


  def showHistory(
                   history: List[HistoryEntry]
                 ): Unit = {

    if (history.isEmpty) {
      println("История пуста")
      return
    }

    history.foreach { entry =>
      println()
      println(
        entry.id +
          " " +
          formatDateTime(
            entry.timestamp
          )
      )

      println(
        entry.operation +
          " - " +
          entry.target
      )

      println(
        entry.status +
          ": " +
          entry.details
      )
    }
  }


  def quarantineMenu(
                      quarantine: List[QuarantineEntry],
                      selected: List[Candidate],
                      history: List[HistoryEntry],
                      config: AppConfig
                    ): QuarantineState = {

    var current =
      quarantine

    var currentHistory =
      history

    var currentSelected =
      selected

    var running = true

    while (running) {

      println()
      println("Карантин")
      println("1 - Добавить выбранные")
      println("2 - Показать")
      println("3 - Восстановить")
      println("4 - Просроченные")
      println("5 - Удалить все просроченные")
      println("6 - Удалить один просроченный")
      println("7 - Продлить хранение")
      println("0 - Назад")
      print("Выбор: ")

      val command =
        scala.io.StdIn
          .readLine()
          .trim

      command match {

        case "1" =>
          val before =
            current.size

          current =
            quarantineSelected(
              currentSelected,
              current,
              config
            )

          val moved =
            current.size - before

          if (moved > 0) {
            currentHistory =
              addHistory(
                currentHistory,
                "quarantine",
                moved + " объектов",
                "success",
                "Перемещение в карантин"
              )

            currentSelected =
              currentSelected.filter {
                candidate =>

                  try {
                    Files.exists(
                      Paths.get(
                        candidate.path
                      )
                    )
                  } catch {
                    case _: Exception =>
                      false
                  }
              }
          }

        case "2" =>
          showQuarantine(current)

        case "3" =>
          val before =
            current.size

          current =
            restoreFromQuarantine(
              current
            )

          if (
            current.size < before
          ) {
            currentHistory =
              addHistory(
                currentHistory,
                "restore",
                "object",
                "success",
                "Восстановление"
              )
          }

        case "4" =>
          showExpired(current)

        case "5" =>
          val before =
            current.size

          current =
            purgeExpired(current)

          val deleted =
            before - current.size

          if (deleted > 0) {
            currentHistory =
              addHistory(
                currentHistory,
                "delete",
                deleted + " объектов",
                "success",
                "Удаление"
              )
          }

        case "6" =>
          val before =
            current.size

          current =
            purgeOneExpired(
              current
            )

          if (
            current.size < before
          ) {
            currentHistory =
              addHistory(
                currentHistory,
                "delete",
                "object",
                "success",
                "Удаление"
              )
          }

        case "7" =>
          val before =
            current

          current =
            extendRetention(
              current
            )

          if (before != current) {
            currentHistory =
              addHistory(
                currentHistory,
                "extend",
                "object",
                "success",
                "Продление срока"
              )
          }

        case "0" =>
          running = false

        case _ =>
          println("Неверный пункт")
      }
    }

    QuarantineState(
      current,
      currentHistory,
      currentSelected
    )
  }


  def showCategoryStatistics(
                              candidates: List[Candidate]
                            ): Unit = {

    if (candidates.isEmpty)
      return

    val categories =
      candidates
        .map(
          candidate =>
            candidate.category
        )
        .distinct

    println()
    println("По категориям:")

    categories.foreach {
      category =>

        val items =
          candidates.filter(
            candidate =>
              candidate.category ==
                category
          )

        var size = 0L

        items.foreach {
          candidate =>
            size += candidate.size
        }

        println(
          category +
            ": " +
            items.size +
            " объектов, " +
            formatSize(size)
        )
    }
  }


  def showScanReport(
                      reports: List[ScanReport]
                    ): Unit = {

    if (reports.isEmpty) {
      println("Отчета пока нет")
      return
    }

    var checked = 0
    var found = 0
    var errors = 0
    var size = 0L

    reports.foreach { report =>
      println()
      println(
        "Точка: " +
          report.rootId
      )

      println(
        "Путь: " +
          report.rootPath
      )

      println(
        "Проверено: " +
          report.checkedCount
      )

      println(
        "Найдено: " +
          report.candidates.size
      )

      println(
        "Ошибок: " +
          report.errorCount
      )

      checked +=
        report.checkedCount

      found +=
        report.candidates.size

      errors +=
        report.errorCount

      report.candidates.foreach {
        candidate =>
          size += candidate.size
      }
    }

    println()
    println(
      "Всего проверено: " +
        checked
    )

    println(
      "Всего найдено: " +
        found
    )

    println(
      "Размер: " +
        formatSize(size)
    )

    println(
      "Ошибок: " +
        errors
    )

    val allCandidates =
      reports.flatMap(
        report =>
          report.candidates
      )

    showCategoryStatistics(
      allCandidates
    )
  }


  def showQuarantineStatistics(
                                quarantine: List[QuarantineEntry]
                              ): Unit = {

    if (quarantine.isEmpty) {
      println("Карантин пуст")
      return
    }

    var size = 0L
    var expired = 0

    quarantine.foreach { entry =>
      size += entry.size

      if (isExpired(entry))
        expired += 1
    }

    println(
      "Объектов: " +
        quarantine.size
    )

    println(
      "Размер: " +
        formatSize(size)
    )

    println(
      "Просрочено: " +
        expired
    )
  }


  def showHistoryStatistics(
                             history: List[HistoryEntry]
                           ): Unit = {

    if (history.isEmpty) {
      println("История пуста")
      return
    }

    println(
      "Всего операций: " +
        history.size
    )

    val operations =
      history
        .map(
          entry =>
            entry.operation
        )
        .distinct

    operations.foreach {
      operation =>

        val count =
          history.count(
            entry =>
              entry.operation ==
                operation
          )

        println(
          operation +
            ": " +
            count
        )
    }
  }


  def buildScanReportText(
                           reports: List[ScanReport]
                         ): String = {

    if (reports.isEmpty)
      return "Отчет отсутствует"

    var text =
      "Отчет сканирования\n\n"

    var checked = 0
    var found = 0
    var errors = 0
    var size = 0L

    reports.foreach { report =>

      text +=
        "Точка: " +
          report.rootId +
          "\n"

      text +=
        "Путь: " +
          report.rootPath +
          "\n"

      text +=
        "Проверено: " +
          report.checkedCount +
          "\n"

      text +=
        "Найдено: " +
          report.candidates.size +
          "\n"

      text +=
        "Ошибок: " +
          report.errorCount +
          "\n\n"

      checked +=
        report.checkedCount

      found +=
        report.candidates.size

      errors +=
        report.errorCount

      report.candidates.foreach {
        candidate =>
          size += candidate.size
      }
    }

    text +=
      "Всего проверено: " +
        checked +
        "\n"

    text +=
      "Всего найдено: " +
        found +
        "\n"

    text +=
      "Размер: " +
        formatSize(size) +
        "\n"

    text +=
      "Ошибок: " +
        errors +
        "\n"

    text
  }


  def saveReport(
                  reports: List[ScanReport]
                ): Boolean = {

    try {
      val file =
        getReportFile()

      val parent =
        file.getParent

      if (
        parent != null &&
          !Files.exists(parent)
      ) {
        Files.createDirectories(parent)
      }

      Files.writeString(
        file,
        buildScanReportText(
          reports
        ),
        StandardCharsets.UTF_8
      )

      println(
        "Сохранено в " +
          file
      )

      true

    } catch {
      case e: Exception =>
        println(
          "Ошибка отчета: " +
            e.getMessage
        )

        false
    }
  }


  def reportMenu(
                  scanState: ScanState,
                  quarantine: List[QuarantineEntry],
                  history: List[HistoryEntry]
                ): Unit = {

    var running = true

    while (running) {
      println()
      println("Отчет")
      println("1 - Сканирование")
      println("2 - Карантин")
      println("3 - История")
      println("4 - Сохранить в файл")
      println("0 - Назад")
      print("Выбор: ")

      val command =
        scala.io.StdIn
          .readLine()
          .trim

      command match {

        case "1" =>
          showScanReport(
            scanState.reports
          )

        case "2" =>
          showQuarantineStatistics(
            quarantine
          )

        case "3" =>
          showHistoryStatistics(
            history
          )

        case "4" =>
          saveReport(
            scanState.reports
          )

        case "0" =>
          running = false

        case _ =>
          println("Неверный пункт")
      }
    }
  }


  def main(
            args: Array[String]
          ): Unit = {

    var config =
      try {
        val loaded =
          loadConfig()

        if (
          validateConfig(loaded)
        ) {
          loaded
        } else {
          println(
            "Используется config по умолчанию"
          )

          createDefaultConfig()
        }

      } catch {
        case e: Exception =>
          println(
            "Ошибка config: " +
              e.getMessage
          )

          createDefaultConfig()
      }

    setLogFile(
      config.logFile
    )

    log("Запуск программы")

    createQuarantineDirectory(
      config
    )

    val state =
      loadState(config)

    var roots =
      config.roots

    var quarantine =
      state.quarantine

    var history =
      state.history

    var scanState =
      ScanState(
        List.empty[Candidate],
        List.empty[Candidate],
        List.empty[ScanReport]
      )

    val expired =
      getExpiredEntries(
        quarantine
      )

    if (expired.nonEmpty) {

      var size = 0L

      expired.foreach {
        entry =>
          size += entry.size
      }

      println(
        "Есть просроченные объекты: " +
          expired.size
      )

      println(
        "Размер: " +
          formatSize(size)
      )
    }

    var running = true

    while (running) {

      showMainMenu()

      val command =
        scala.io.StdIn
          .readLine()
          .trim

      command match {

        case "1" =>
          roots =
            rootsMenu(
              roots,
              config
            )

          config =
            config.copy(
              roots = roots
            )

          saveConfig(config)

        case "2" =>
          val oldReports =
            scanState.reports

          scanState =
            scanMenu(
              roots,
              scanState,
              config
            )

          if (
            scanState.reports !=
              oldReports &&
              scanState.reports.nonEmpty
          ) {
            history =
              addHistory(
                history,
                "scan",
                "roots",
                "success",
                "Найдено: " +
                  scanState
                    .candidates
                    .size
              )

            saveState(
              quarantine,
              history,
              config
            )
          }

        case "3" =>
          val result =
            quarantineMenu(
              quarantine,
              scanState.selected,
              history,
              config
            )

          quarantine =
            result.quarantine

          history =
            result.history

          scanState =
            scanState.copy(
              selected =
                result.selected
            )

          saveState(
            quarantine,
            history,
            config
          )

        case "4" =>
          showHistory(history)

        case "5" =>
          reportMenu(
            scanState,
            quarantine,
            history
          )

        case "6" =>
          showProfiles(
            config.profiles
          )

          showRules(
            config.rules
          )

        case "7" =>
          config =
            reloadConfig(
              config
            )

          setLogFile(
            config.logFile
          )

          roots =
            config.roots

          createQuarantineDirectory(
            config
          )

          scanState =
            ScanState(
              List.empty[Candidate],
              List.empty[Candidate],
              List.empty[ScanReport]
            )

        case "0" =>
          config =
            config.copy(
              roots = roots
            )

          saveConfig(config)

          saveState(
            quarantine,
            history,
            config
          )

          log(
            "Завершение программы"
          )

          println("Выход")

          running = false

        case _ =>
          println("Неверный пункт")
      }
    }
  }
}