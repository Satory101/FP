package cleaner

case class IO[A](run: () => A) {
  def map[B](f: A => B): IO[B] =
    IO(() => {
      val value = run()
      f(value)
    })

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO(() => {
      val value = run()
      val next = f(value)
      next.run()
    })
}

object IO {
  def pure[A](value: A): IO[A] = IO(() => value)
  def delay[A](value: => A): IO[A] = IO(() => value)

  def loop[A](initial: A)(continue: A => Boolean)(step: A => IO[A]): IO[Unit] = IO.delay {
    def next(state: A): Unit =
      if (continue(state)) next(step(state).run())

    next(initial)
  }
}
