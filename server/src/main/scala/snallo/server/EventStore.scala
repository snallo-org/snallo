package snallo.server

import snallo.*
import snallo.Json.{Reader, Writer}
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.StandardOpenOption.{CREATE, READ, WRITE}
import java.nio.file.attribute.PosixFilePermissions
import scala.collection.mutable

class StoreError(message: String) extends Exception(message)

/** Logs on disk: one text file for each log, with one JSON value on each line.
  *
  * A value is safely on disk when `append` returns. If the server is stopped in the middle of a line, that half line is
  * removed the next time the log is read. Only one server at a time can use a directory. Used by one thread at a time.
  */
class EventStore(dir: Path) extends AutoCloseable:

  private val files = mutable.Map.empty[String, FileChannel]

  createPrivateDirectory()

  private val lockFile = FileChannel.open(dir.resolve("lock"), CREATE, WRITE)

  private val isLocked =
    try lockFile.tryLock() != null
    catch case _: java.nio.channels.OverlappingFileLockException => false

  if !isLocked then
    lockFile.close()
    throw StoreError(s"$dir is used by another snallo server. Stop it first.")

  /** Everything in a log, oldest first. */
  def readAll[A: Reader](log: String): Vector[A] =
    val file = open(log)
    removeHalfLine(file)
    val text = String(Files.readAllBytes(pathOf(log)), UTF_8)
    text.linesIterator.zipWithIndex.map: (line, i) =>
      Json.decode[A](line).getOrElse(throw StoreError(s"${pathOf(log)}: line ${i + 1} cannot be understood."))
    .toVector

  def append[A: Writer](log: String, value: A): Unit =
    val file = open(log)
    val bytes = ByteBuffer.wrap((Json.encode(value) + "\n").getBytes(UTF_8))
    file.position(file.size)
    while bytes.hasRemaining do file.write(bytes)
    file.force(false)

  def close(): Unit =
    files.values.foreach(_.close())
    files.clear()
    lockFile.close()

  private def pathOf(log: String): Path =
    require(log.matches("[A-Za-z0-9_-]+"), s"bad name of log: $log")
    dir.resolve(s"$log.jsonl")

  private def open(log: String): FileChannel =
    files.getOrElseUpdate(log, FileChannel.open(pathOf(log), CREATE, READ, WRITE))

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

  private def createPrivateDirectory(): Unit =
    if !Files.exists(dir) then
      Files.createDirectories(dir)
      if dir.getFileSystem.supportedFileAttributeViews.contains("posix") then
        Files.setPosixFilePermissions(dir, PosixFilePermissions.fromString("rwx------"))
