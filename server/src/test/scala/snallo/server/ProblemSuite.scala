package snallo.server

class ProblemSuite extends munit.FunSuite:

  test("errorsAreReported: the log says what and where, but not what a Snallian may have written"):
    val log = Problem.describe(RuntimeException("dear diary", IllegalStateException("secret")))
    assert(log.contains("RuntimeException") && log.contains("IllegalStateException") && log.contains("ProblemSuite"), log)
    assert(!log.contains("dear diary") && !log.contains("secret"), log)

  test("errorsAreReported: the log says why something could not be saved"):
    val log = Problem.describe(CannotSave(java.io.IOException("No space left on client")))
    assert(log.contains("No space left on client"), log)
