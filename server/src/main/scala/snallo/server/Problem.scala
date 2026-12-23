package snallo.server

import java.io.IOException

/** Thrown when something could not be saved. The server must then stop, since what it has in memory may differ from what
  * is on disk. It is safe to start it again.
  */
class CannotSave(cause: Throwable) extends Exception(cause)

object Problem:
  /** For the log: what went wrong and where in the code. Messages of exceptions are left out, except about files and
    * network, since they can contain what a member has written.
    */
  def describe(problem: Throwable): String =
    val causes = Iterator.iterate(problem)(_.getCause).takeWhile(_ != null).take(5)
    causes.map: e =>
      val message = e match
        case _: (IOException | StoreError) => s": ${e.getMessage}"
        case _                             => ""
      val places = e.getStackTrace.take(15).map(place => s"\n    at $place").mkString
      s"${e.getClass.getName}$message$places"
    .mkString("\n  caused by ")
