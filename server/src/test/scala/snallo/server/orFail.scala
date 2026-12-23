package snallo.server

extension [A](result: Either[String, A])
  /** The value, or a failed test that says what was wrong. */
  def orFail(using munit.Location): A = result.fold(munit.Assertions.fail(_), identity)
