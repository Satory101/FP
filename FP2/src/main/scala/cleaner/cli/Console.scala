package cleaner.cli

import cleaner.IO
import cleaner.model.{AppError, SearchRoot, Session}
import cleaner.model.AppError.{InvalidInput, UnknownChoice}

trait Console {
  def read(prompt: String): IO[String]
  def printLine(text: String): IO[Unit]

  def printLines(lines: List[String]): IO[Unit] =
    IO.loop(lines)(remaining => remaining.nonEmpty) { remaining =>
      printLine(remaining.head).map(printed => remaining.tail)
    }
}

class Terminal extends Console {
  def read(prompt: String): IO[String] = IO.delay {
    Predef.println(prompt)
    scala.Console.flush()
    scala.io.StdIn.readLine()
  }
  def printLine(text: String): IO[Unit] = IO.delay(Predef.println(text))
}

case class Input[A](io: IO[Either[AppError, Option[A]]]) {
  def map[B](f: A => B): Input[B] = Input[B](io.map {
    case Left(error) => Left(error)
    case Right(None) => Right(None)
    case Right(Some(value)) => Right(Some(f(value)))
  })

  def flatMap[B](f: A => Input[B]): Input[B] = Input[B](io.flatMap[Either[AppError, Option[B]]] {
    case Left(error) => IO.pure(Left(error))
    case Right(None) => IO.pure(Right(None))
    case Right(Some(value)) => f(value).io
  })
}

class Dialog(console: Console) {

  def line(prompt: String): IO[Option[String]] = console.read(prompt).map { raw =>
    val value = raw.trim
    if (value != ":назад") Some(value) else None
  }

  def text(prompt: String): Input[String] = Input[String](line(prompt).map {
    case None => Right(None)
    case Some(s) => Either.cond(s.nonEmpty, Some(s), InvalidInput("непустой текст", s))
  })

  def number(prompt: String, min: Int, max: Int): Input[Int] = Input[Int](line(prompt).map {
    case None => Right(None)
    case Some(s) =>
      val parsed = s.toIntOption
      val inRange = parsed.filter(number => number >= min && number <= max)
      inRange.toRight(InvalidInput(s"число $min..$max", s)).map(number => Some(number))
  })

  def choose[A](title: String, items: List[(String, A)]): Input[A] = {
    val numbered = items.zipWithIndex
    val options = numbered.map {
      case ((label, value), index) => (index + 1).toString -> value
    }.toMap
    val lines = numbered.map {
      case ((label, value), index) => s"${index + 1} - $label"
    }
    val action: IO[Either[AppError, Option[A]]] = for {
      titlePrinted <- console.printLine(title)
      optionsPrinted <- console.printLines(lines)
      cancelPrinted <- console.printLine("0 - Отмена")
      key <- line("Выбор: ")
    } yield key match {
      case None => Right(None)
      case Some("0") => Right(None)
      case Some(k) => options.get(k).toRight(UnknownChoice(k)).map(value => Some(value))
    }
    Input(action)
  }

  def confirm[A](message: String, value: => A): Input[A] = Input[A](for {
    messagePrinted <- console.printLine(message)
    answer <- line("Подтвердить? (да/нет): ")
  } yield answer match {
    case None => Right(None)
    case Some(s) =>
      val answers = Map("да" -> true, "yes" -> true, "нет" -> false, "no" -> false)
      answers.get(s.toLowerCase(java.util.Locale.ROOT))
        .toRight(InvalidInput("да/нет", s)).map { yes =>
          if (yes) Some(value) else None
        }
  })

  def root(s: Session, old: Option[SearchRoot]): Input[SearchRoot] = {
    def field(label: String, previous: Option[String]): Input[String] = {
      val suffix = previous.map(v => s" [$v]").getOrElse("")
      Input[String](line(label + suffix + ": ").map {
        case None => Right(None)
        case Some(raw) =>
          val entered = if (raw.nonEmpty) Some(raw) else previous
          entered.toRight(InvalidInput(label, raw)).map(value => Some(value))
      })
    }

    def idInput: Input[String] = old match {
      case Some(r) => Input(IO.pure[Either[AppError, Option[String]]](Right(Some(r.id))))
      case None => field("id", None)
    }

    def exclusionsInput: Input[List[String]] = {
      val previous = old.map(root => root.exclusions.mkString(";")).filter(text => text.nonEmpty)
      val suffix = previous.map(v => s" [$v]; Enter — сохранить, '-' — очистить").getOrElse("")
      Input[List[String]](line("Исключения через ';' (можно пусто)" + suffix + ": ").map {
        case None => Right(None)
        case Some(raw) =>
          val text =
            if (raw == "-") ""
            else if (raw.nonEmpty) raw
            else previous.getOrElse("")
          val exclusions = text.split(";").toList.map(text => text.trim).filter(text => text.nonEmpty)
          Right(Some(exclusions))
      })
    }

    for {
      id <- idInput
      name <- field("Название", old.map(root => root.name))
      path <- field("Каталог", old.map(root => root.path))
      profile <- choose("Профиль", s.config.profiles.map(p => p.name -> p.name))
      depth <- number("Глубина (0 — только корень): ", 0, s.config.maximumScanDepth)
      enabled <- choose("Состояние точки", List("Включена" -> true, "Выключена" -> false))
      exclusions <- exclusionsInput
    } yield SearchRoot(id, name, path, profile, depth, enabled, exclusions)
  }
}
