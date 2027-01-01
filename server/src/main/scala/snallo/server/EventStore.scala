package snallo.server

import snallo.*
import snallo.Json.{Reader, Writer}
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.StandardCopyOption.{ATOMIC_MOVE, REPLACE_EXISTING}
import java.nio.file.StandardOpenOption.{CREATE, READ, WRITE}
import java.nio.file.attribute.PosixFilePermissions
import scala.collection.mutable

/** Logs on disk: one text file for each log, with one JSON value on each line.
  *
  * A value is safely on disk when `append` returns. If the server is stopped in the middle of a line, that half line is
  * removed the next time the log is read. Only one server at a time can use a directory. Used by one thread at a time.
  */
class EventStore private (dir: Path, lockFile: FileChannel) extends AutoCloseable:

  private val files = mutable.Map.empty[String, FileChannel]

  /** Everything in a log, oldest first, or a text that says what is wrong with it. */
  def readAll[A: Reader](log: String): Either[String, Vector[A]] =
    removeHalfLine(open(log))
    EventStore.decodeLines(pathOf(log), String(Files.readAllBytes(pathOf(log)), UTF_8))

  def append[A: Writer](log: String, value: A): Unit =
    val file = open(log)
    val bytes = ByteBuffer.wrap((Json.encode(value) + "\n").getBytes(UTF_8))
    file.position(file.size)
    while bytes.hasRemaining do file.write(bytes)
    file.force(false)

  /** The log then has only these values, and nothing is left of what was there before. A crash leaves either the old or the new. */
  def replaceAll[A: Writer](log: String, values: Seq[A]): Unit =
    val temporary = dir.resolve(s"$log.new")
    Files.deleteIfExists(temporary)
    val file = EventStore.openPrivateFile(temporary)
    try
      val bytes = ByteBuffer.wrap(values.map(Json.encode(_) + "\n").mkString.getBytes(UTF_8))
      while bytes.hasRemaining do file.write(bytes)
      file.force(true)
    finally file.close()
    files.remove(log).foreach(_.close())
    Files.move(temporary, pathOf(log), ATOMIC_MOVE, REPLACE_EXISTING)
    // Otherwise the old file could come back after a power failure, without what has been added to the new one.
    if EventStore.hasPermissions(dir) then
      val directory = FileChannel.open(dir, READ)
      try directory.force(true) finally directory.close()

  def close(): Unit =
    files.values.foreach(_.close())
    files.clear()
    lockFile.close()

  private def pathOf(log: String): Path =
    EventStore.pathOf(dir, log)

  private def open(log: String): FileChannel =
    files.getOrElseUpdate(log, EventStore.openPrivateFile(pathOf(log)))

  private def removeHalfLine(file: FileChannel): Unit =
    val oneByte = ByteBuffer.allocate(1)
    def isNewlineAt(position: Long): Boolean =
      oneByte.clear()
      file.read(oneByte, position)
      oneByte.get(0) == '\n'
    var end = file.size
    while end > 0 && !isNewlineAt(end - 1) do end -= 1
    if end < file.size then
      file.truncate(end)
      file.force(false)

object EventStore:
  /** Left says what is wrong. */
  def open(dir: Path): Either[String, EventStore] =
    createPrivateDirectory(dir)
    val lockFile = openPrivateFile(dir.resolve("lock"))
    if takeLock(lockFile) then
      deleteHalfReplacements(dir)
      Right(EventStore(dir, lockFile))
    else
      lockFile.close()
      Left(s"$dir is used by another snallo server. Stop it first.")

  /** What a log says now. It changes nothing, and works also while a server uses the directory. */
  def peek[A: Reader](dir: Path, log: String): Either[String, Vector[A]] =
    val path = pathOf(dir, log)
    if !Files.exists(path) then Left(s"There is no $path")
    else
      val text = String(Files.readAllBytes(path), UTF_8)
      decodeLines(path, text.take(text.lastIndexOf('\n') + 1)) // the last line may be only half written

  private def pathOf(dir: Path, log: String): Path =
    require(log.matches("[A-Za-z0-9_-]+"), s"bad name of log: $log")
    dir.resolve(s"$log.jsonl")

  private def decodeLines[A: Reader](path: Path, text: String): Either[String, Vector[A]] =
    allOrFirstProblem:
      text.linesIterator.toVector.zipWithIndex.map: (line, i) =>
        Json.decode[A](line).toRight(s"$path: line ${i + 1} cannot be understood.")

  def allOrFirstProblem[A](results: Vector[Either[String, A]]): Either[String, Vector[A]] =
    val (problems, values) = results.partitionMap(identity)
    problems.headOption.toLeft(values)

  /** If the server was stopped in the middle of `replaceAll`, something that should be gone could otherwise stay in the new file. */
  private def deleteHalfReplacements(dir: Path): Unit =
    val found = Files.newDirectoryStream(dir, "*.new")
    try found.forEach(Files.delete(_)) finally found.close()

  /** False if another server has the lock. */
  private def takeLock(lockFile: FileChannel): Boolean =
    try lockFile.tryLock() != null
    catch case _: java.nio.channels.OverlappingFileLockException => false

  /** A new file can only be read by the user who runs the server, also if the directory was made by someone else. */
  private def openPrivateFile(path: Path): FileChannel =
    val onlyOwner = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))
    val attributes = if hasPermissions(path) then Seq(onlyOwner) else Seq.empty
    FileChannel.open(path, java.util.Set.of(CREATE, READ, WRITE), attributes*)

  private def hasPermissions(path: Path): Boolean =
    path.getFileSystem.supportedFileAttributeViews.contains("posix")

  private def createPrivateDirectory(dir: Path): Unit =
    if !Files.exists(dir) then
      Files.createDirectories(dir)
      if hasPermissions(dir) then
        Files.setPosixFilePermissions(dir, PosixFilePermissions.fromString("rwx------"))
