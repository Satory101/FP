package cleaner

import cleaner.cli.{Controller, Renderer, Terminal}
import cleaner.model.AppError
import cleaner.service.Application
import cleaner.storage.{FileSystem, Repository}

object Main {
  def main(args: Array[String]): Unit = {
    val terminal = new Terminal
    val repository: Either[AppError, Repository] = args.toList match {
      case Nil => Right(Repository.standard)
      case "--data-dir" :: path :: Nil => FileSystem.path(path).map(Repository.isolated)
      case _ => Left(AppError.InvalidInput("аргументы: --data-dir <каталог>", args.mkString(" ")))
    }
    repository.flatMap { repo =>
      val app = new Application(repo)
      app.load().map(session => new Controller(app, terminal).run(session))
    }.left.foreach(e => terminal.printLine(Renderer.error(e)))
  }
}
