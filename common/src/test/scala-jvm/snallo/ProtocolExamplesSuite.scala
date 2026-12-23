package snallo

import java.nio.file.{Files, Path}
import scala.compiletime.constValueTuple
import scala.deriving.Mirror
import scala.jdk.CollectionConverters.*
import Json.given

/** Checks that PROTOCOL.md and the code agree. Runs on the JVM only, since it reads a file. */
class ProtocolExamplesSuite extends munit.FunSuite:

  private inline def caseNames[A](using m: Mirror.SumOf[A]): Set[String] =
    constValueTuple[m.MirroredElemLabels].toList.map(_.toString).toSet

  private val examples = Files.readAllLines(Path.of("PROTOCOL.md")).asScala.toSeq.filter(_.startsWith("{"))

  private val toServer = examples.flatMap(e => Json.decode[ToServer](e).map(e -> _))
  private val toClient = examples.flatMap(e => Json.decode[ToClient](e).map(e -> _))

  test("every example can be read, in one direction only"):
    for e <- examples do
      val directions = toServer.count(_._1 == e) + toClient.count(_._1 == e)
      assertEquals(directions, 1, e)

  test("every example is written exactly as the code writes it"):
    for (example, message) <- toServer do assertEquals(Json.encode(message), example)
    for (example, message) <- toClient do assertEquals(Json.encode(message), example)

  test("every message type has an example"):
    assertEquals(toServer.map(_._2.productPrefix).toSet, caseNames[ToServer])
    assertEquals(toClient.map(_._2.productPrefix).toSet, caseNames[ToClient])
