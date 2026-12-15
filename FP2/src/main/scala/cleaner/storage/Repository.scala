package cleaner.storage

import cleaner.model.{AppError, AppState, AppConfig}
import cleaner.domain.{Defaults, Rules}
import java.nio.file.{Path, Paths}

class Repository(val configFile: Path, val defaults: AppConfig) {
  def loadConfig(): Either[AppError, AppConfig] = FileSystem.read(configFile).flatMap {
    case None => saveConfig(defaults).map(saved => defaults)
    case Some(lines) => Codec.parseConfig(lines, defaults, configFile.toString).flatMap(Rules.validate)
  }
  def saveConfig(c: AppConfig): Either[AppError, Unit] =
    Rules.validate(c).flatMap(x => FileSystem.write(configFile, Codec.configLines(x)))
  def loadState(c: AppConfig): Either[AppError, AppState] =
    FileSystem.path(c.stateFile).flatMap { path =>
      FileSystem.read(path).flatMap {
        case None => Right(AppState(List.empty, List.empty))
        case Some(lines) => Codec.parseState(lines, path.toString)
      }
    }
  def saveState(c: AppConfig, s: AppState): Either[AppError, Unit] =
    FileSystem.path(c.stateFile).flatMap(p => FileSystem.write(p, Codec.stateLines(s)))
}
object Repository {
  def standard: Repository = new Repository(
    Paths.get(System.getProperty("user.home"), ".temporary-cleaner", "config.txt"), Defaults.config)
  def isolated(directory: Path): Repository = {
    val base = directory.toAbsolutePath.normalize()
    new Repository(base.resolve("config.txt"), Defaults.config.copy(
      quarantineDirectory = base.resolve("quarantine").toString,
      stateFile = base.resolve("state.txt").toString, logFile = base.resolve("application.log").toString))
  }
}
