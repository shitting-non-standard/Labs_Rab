// Ленивая монада ввода-вывода. Побочные эффекты выполняются только при run().
final case class IO[+A](run: () => A) {
  // # IO: map изменяет результат, но не запускает действие при создании IO.
  def map[B](f: A => B): IO[B] = IO(() => f(run()))
  // # IO: flatMap связывает два эффекта: второй зависит от результата первого.
  def flatMap[B](f: A => IO[B]): IO[B] = IO(() => f(run()).run())
}

object IO {
  // # IO: pure помещает уже вычисленное значение в IO без дополнительных эффектов.
  def pure[A](value: A): IO[A] = IO(() => value)
  // # IO: Параметр по имени => A откладывает вычисление до вызова run().
  def delay[A](effect: => A): IO[A] = IO(() => effect)
  // # IO: Пустое действие для веток, в которых ничего не нужно выполнять.
  val unit: IO[Unit] = pure(())

  // # IO: Единственное место обычного консольного вывода; результат — IO[Unit].
  def println(value: Any): IO[Unit] = delay(Predef.println(value))
  def println(): IO[Unit] = delay(Predef.println())

  // Строгий порядок и постоянная глубина стека даже для больших списков файлов.
  // # IO: Выполняем эффекты по порядку и собираем их результаты; построение IO ничего не запускает.
  def traverse[A, B](values: List[A])(f: A => IO[B]): IO[List[B]] =
    delay {
      val result = List.newBuilder[B]
      values.foreach(value => result += f(value).run())
      result.result()
    }

  // Без рекурсивного роста стека при длительном интерактивном цикле.
  def tailRecM[S, A](initial: S)(step: S => IO[Either[S, A]]): IO[A] =
    delay {
      // # IO: Left продолжает цикл, Right возвращает ответ. Option и .get не нужны.
      // @tailrec гарантирует, что компилятор преобразует рекурсию в цикл.
      @scala.annotation.tailrec
      def loop(state: S): A =
        step(state).run() match {
          case Left(next) => loop(next)
          case Right(value) => value
        }
      loop(initial)
    }

  // # IO: В отличие от обычного foreach, запускает каждое IO, но только внутри delay.
  def foreach[A](values: Iterable[A])(f: A => IO[Unit]): IO[Unit] =
    delay(values.foreach(value => f(value).run()))
}
