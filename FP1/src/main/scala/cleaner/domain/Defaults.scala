package cleaner.domain

import cleaner.model._

object Defaults {
  def config: AppConfig = {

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


}
