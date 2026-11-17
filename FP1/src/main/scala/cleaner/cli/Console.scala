package cleaner.cli

import cleaner.model._
import cleaner.model.AppError._

trait Console {
  def read(prompt: String): String
  def printLine(text: String): Unit
}
class Terminal extends Console {
  def read(prompt: String): String = {
    Predef.println(prompt)
    scala.Console.flush()
    scala.io.StdIn.readLine()
  }
  def printLine(text: String): Unit = Predef.println(text)
}

class Dialog(console: Console) {
  type Input[A] = Either[AppError, Option[A]]
  def line(prompt: String): Option[String] = {
    val value = console.read(prompt).trim
    Option.when(value != ":назад")(value)
  }
  def text(prompt: String): Input[String] = line(prompt).fold[Input[String]](Right(None)) { s =>
    Either.cond(s.nonEmpty, Some(s), InvalidInput("непустой текст", s))
  }
  def number(prompt: String, min: Int, max: Int): Input[Int] = line(prompt).fold[Input[Int]](Right(None)) { s =>
    s.toIntOption.filter(n => n >= min && n <= max).toRight(InvalidInput(s"число $min..$max", s)).map(Some(_))
  }
  def choose[A](title: String, items: List[(String, A)]): Input[A] = {
    console.printLine(title)
    val options = items.zipWithIndex.map { case ((label, value), index) =>
      val key = (index + 1).toString
      console.printLine(s"$key - $label")
      key -> value
    }.toMap
    console.printLine("0 - Отмена")
    line("Выбор: ").fold[Input[A]](Right(None)) { key =>
      if (key == "0") Right(None) else options.get(key).toRight(UnknownChoice(key)).map(Some(_))
    }
  }
  def confirm[A](message: String, value: => A): Input[A] = {
    console.printLine(message)
    line("Подтвердить? (да/нет): ").fold[Input[A]](Right(None)) { s =>
      Map("да" -> true, "yes" -> true, "нет" -> false, "no" -> false).get(s.toLowerCase(java.util.Locale.ROOT))
        .toRight(InvalidInput("да/нет", s)).map(yes => Option.when(yes)(value))
    }
  }

  def root(s: Session, old: Option[SearchRoot]): Input[SearchRoot] = {
    def field(label: String, previous: Option[String]): Input[String] = {
      val suffix = previous.map(v => s" [$v]").getOrElse("")
      line(label + suffix + ": ").fold[Input[String]](Right(None)) { raw =>
        Option(raw).filter(_.nonEmpty).orElse(previous).toRight(InvalidInput(label, raw)).map(Some(_))
      }
    }
    def bind[A, B](input: Input[A])(f: A => Input[B]): Input[B] = input.flatMap {
      case None => Right(None)
      case Some(a) => f(a)
    }
    def idInput: Input[String] = old.map(r => Right(Some(r.id))).getOrElse(field("id", None))
    bind(idInput) { id => bind(field("Название", old.map(_.name))) { name =>
      bind(field("Каталог", old.map(_.path))) { path =>
        bind(choose("Профиль", s.config.profiles.map(p => p.name -> p.name))) { profile =>
          bind(number("Глубина (0 — только корень): ", 0, s.config.maximumScanDepth)) { depth =>
            bind(choose("Состояние точки", List("Включена" -> true, "Выключена" -> false))) { enabled =>
              val previous = old.map(_.exclusions.mkString(";")).filter(_.nonEmpty)
              val suffix = previous.map(v => s" [$v]; Enter — сохранить, '-' — очистить").getOrElse("")
              line("Исключения через ';' (можно пусто)" + suffix + ": ") match {
                case None => Right(None)
                case Some(raw) =>
                  val exclusions = if (raw == "-") Nil else
                    Option(raw).filter(_.nonEmpty).orElse(previous).toList.flatMap(_.split(";").toList.map(_.trim).filter(_.nonEmpty))
                  Right(Some(SearchRoot(id, name, path, profile, depth, enabled, exclusions)))
              }
            }
          }
        }
      }
    }}
  }
  def andThen[A, B](input: Input[A])(f: A => Input[B]): Input[B] = input.flatMap {
    case None => Right(None)
    case Some(value) => f(value)
  }
}
