package cleaner

import cleaner.cli.{Controller, Renderer, Terminal}
import cleaner.model.AppError
import cleaner.service.Application
import cleaner.storage.{FileSystem, Repository}

object Main {
  def program(args: Array[String]): IO[Unit] = {
    val terminal = new Terminal
    val repository: IO[Either[AppError, Repository]] = IO.delay {
      if (args.isEmpty) Right(Repository.standard)
      else if (args.length == 2 && args(0) == "--data-dir")
        FileSystem.path(args(1)).map(Repository.isolated)
      else
        Left(AppError.InvalidInput("аргументы: --data-dir <каталог>", args.mkString(" ")))
    }
    repository.flatMap {
      case Left(error) => terminal.printLine(Renderer.error(error))
      case Right(repo) =>
        val app = new Application(repo)
        app.load().flatMap {
          case Left(error) => terminal.printLine(Renderer.error(error))
          case Right(session) => new Controller(app, terminal).run(session)
        }
    }
  }

  def main(args: Array[String]): Unit = program(args).run()
}
