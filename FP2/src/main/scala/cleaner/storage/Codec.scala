package cleaner.storage

import cleaner.model.{AppError, SearchRoot, CleanupRule, CleanupProfile, QuarantineEntry, HistoryEntry, AppState, AppConfig}
import cleaner.model.AppError.CorruptData
import java.util.Base64
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Try

object Codec {
  def encode(text: String): String = Base64.getEncoder.encodeToString(text.getBytes(UTF_8))
  def rootToString(root: SearchRoot): String = {
    val exclusions = root.exclusions.map(encode).mkString(",")
    List("ROOT", encode(root.id), encode(root.name), encode(root.path), encode(root.profile),
      root.maxDepth.toString, root.enabled.toString, exclusions).mkString("|")
  }

  def profileToString(profile: CleanupProfile): String = {
    val categories = profile.categories.map(encode).mkString(",")
    List("PROFILE", encode(profile.name), categories).mkString("|")
  }

  def ruleToString(rule: CleanupRule): String = {
    val extensions = rule.extensions.map(encode).mkString(",")
    val exactNames = rule.exactNames.map(encode).mkString(",")
    List("RULE", encode(rule.id), encode(rule.description), encode(rule.category), encode(rule.targetType),
      extensions, exactNames, rule.minimumAgeHours.toString, rule.retentionDays.toString,
      rule.priority.toString, rule.enabled.toString).mkString("|")
  }

  def quarantineToString(entry: QuarantineEntry): String = {
    List("QUARANTINE", encode(entry.id), encode(entry.originalPath), encode(entry.quarantinePath),
      encode(entry.rootId), encode(entry.name), encode(entry.objectType), entry.size.toString,
      entry.movedAt.toString, entry.retentionDays.toString, entry.deleteAfter.toString,
      encode(entry.ruleId), encode(entry.category), encode(entry.status)).mkString("|")
  }

  def historyToString(entry: HistoryEntry): String = {
    List("HISTORY", encode(entry.id), entry.timestamp.toString, encode(entry.operation),
      encode(entry.target), encode(entry.status), encode(entry.details)).mkString("|")
  }

  def configLines(config: AppConfig): List[String] = {
    val settings = List(
      "quarantineDirectory=" + encode(config.quarantineDirectory),
      "stateFile=" + encode(config.stateFile),
      "logFile=" + encode(config.logFile),
      "defaultProfile=" + encode(config.defaultProfile),
      "defaultRetentionDays=" + config.defaultRetentionDays,
      "followSymbolicLinks=" + config.followSymbolicLinks,
      "maximumScanDepth=" + config.maximumScanDepth
    )
    val roots = config.roots.map(rootToString)
    val profiles = config.profiles.map(profileToString)
    val rules = config.rules.map(ruleToString)
    settings ++ roots ++ profiles ++ rules
  }

  def stateLines(state: AppState): List[String] = {
    val quarantine = state.quarantine.map(quarantineToString)
    val history = state.history.map(historyToString)
    quarantine ++ history
  }

  private class Fields(parts: Vector[String], file: String, line: Int) {
    def bad(reason: String): AppError = CorruptData(file, line, reason)
    def raw(i: Int): Either[AppError, String] = parts.lift(i).toRight(bad("Нет поля " + i))
    def decoded(s: String): Either[AppError, String] =
      Try(new String(Base64.getDecoder.decode(s), UTF_8)).toEither.left.map(exception => bad("Неверный Base64"))
    def text(i: Int): Either[AppError, String] = raw(i).flatMap(decoded)
    def int(i: Int): Either[AppError, Int] = raw(i).flatMap(s => s.toIntOption.toRight(bad("Ожидалось Int")))
    def long(i: Int): Either[AppError, Long] = raw(i).flatMap(s => s.toLongOption.toRight(bad("Ожидалось Long")))
    def bool(i: Int): Either[AppError, Boolean] = raw(i).flatMap(s => s.toBooleanOption.toRight(bad("Ожидалось Boolean")))
    def list(i: Int): Either[AppError, List[String]] = raw(i).flatMap { s =>
      sequence(s.split(",", -1).toList.filter(text => text.nonEmpty).map(decoded))
    }
  }
  private def sequence[A](xs: List[Either[AppError, A]]): Either[AppError, List[A]] =
    xs.foldRight[Either[AppError, List[A]]](Right(List.empty[A])) { (current, acc) =>
      for {
        value <- current
        values <- acc
      } yield List(value) ++ values
    }

  def parseConfig(lines: List[String], defaults: AppConfig, file: String): Either[AppError, AppConfig] =
    lines.zipWithIndex.filter { case (line, index) => line.trim.nonEmpty }.foldLeft[Either[AppError, AppConfig]](
      Right(defaults.copy(roots = List.empty, profiles = List.empty, rules = List.empty))) { case (acc, (line, index)) =>
      acc.flatMap { c =>
        val number = index + 1
        val p = line.split("\\|", -1).toVector
        val f = new Fields(p, file, number)
        p.headOption match {
          case Some("ROOT") if p.size == 8 =>
            for {
              id <- f.text(1)
              name <- f.text(2)
              path <- f.text(3)
              profile <- f.text(4)
              depth <- f.int(5)
              enabled <- f.bool(6)
              exclusions <- f.list(7)
            } yield c.copy(roots = c.roots :+ SearchRoot(id, name, path, profile, depth, enabled, exclusions))
          case Some("PROFILE") if p.size == 3 =>
            for {
              name <- f.text(1)
              categories <- f.list(2)
            } yield c.copy(profiles = c.profiles :+ CleanupProfile(name, categories))
          case Some("RULE") if p.size == 11 =>
            for {
              id <- f.text(1)
              desc <- f.text(2)
              cat <- f.text(3)
              kind <- f.text(4)
              ext <- f.list(5)
              names <- f.list(6)
              age <- f.long(7)
              days <- f.int(8)
              priority <- f.int(9)
              enabled <- f.bool(10)
            } yield c.copy(rules = c.rules :+ CleanupRule(id, desc, cat, kind, ext, names, age, days, priority, enabled))
          case unknown =>
            val kv = line.split("=", 2).toVector
            val v = new Fields(kv, file, number)
            kv.headOption match {
              case Some("quarantineDirectory") => v.text(1).map(x => c.copy(quarantineDirectory = x))
              case Some("stateFile") => v.text(1).map(x => c.copy(stateFile = x))
              case Some("logFile") => v.text(1).map(x => c.copy(logFile = x))
              case Some("defaultProfile") => v.text(1).map(x => c.copy(defaultProfile = x))
              case Some("defaultRetentionDays") => v.int(1).map(x => c.copy(defaultRetentionDays = x))
              case Some("followSymbolicLinks") => v.bool(1).map(x => c.copy(followSymbolicLinks = x))
              case Some("maximumScanDepth") => v.int(1).map(x => c.copy(maximumScanDepth = x))
              case unknown => Left(v.bad("Неизвестная или неполная запись config"))
            }
        }
      }
    }

  def parseState(lines: List[String], file: String): Either[AppError, AppState] =
    lines.zipWithIndex.filter { case (line, index) => line.trim.nonEmpty }.foldLeft[Either[AppError, AppState]](Right(AppState(List.empty, List.empty))) {
      case (acc, (line, index)) => acc.flatMap { s =>
        val p = line.split("\\|", -1).toVector
        val f = new Fields(p, file, index + 1)
        p.headOption match {
          case Some("QUARANTINE") if p.size == 14 =>
            for {
              id <- f.text(1)
              orig <- f.text(2)
              path <- f.text(3)
              root <- f.text(4)
              name <- f.text(5)
              kind <- f.text(6)
              size <- f.long(7)
              moved <- f.long(8)
              days <- f.int(9)
              after <- f.long(10)
              rule <- f.text(11)
              cat <- f.text(12)
              status <- f.text(13)
              valuesChecked <- Either.cond(size >= 0 && days >= 0 && after >= moved && id.nonEmpty,
                (), f.bad("Некорректные значения карантина"))
            } yield s.copy(quarantine = s.quarantine :+ QuarantineEntry(id, orig, path, root, name, kind,
              size, moved, days, after, rule, cat, status))
          case Some("HISTORY") if p.size == 7 =>
            for {
              id <- f.text(1)
              time <- f.long(2)
              op <- f.text(3)
              target <- f.text(4)
              status <- f.text(5)
              details <- f.text(6)
            } yield s.copy(history = s.history :+ HistoryEntry(id, time, op, target, status, details))
          case unknown => Left(f.bad("Неизвестная или неполная запись state"))
        }
      }
    }.flatMap(s => Either.cond(s.quarantine.map(entry => entry.id).distinct.size == s.quarantine.size,
      s, CorruptData(file, 0, "Повторяются id карантина")))
}
