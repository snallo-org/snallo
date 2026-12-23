package snallo

class ChannelLogSuite extends munit.FunSuite:

  private val alma = MemberId("m1")
  private val bo   = MemberId("m2")

  private def posted(by: MemberId, sendId: String, text: String): Event =
    Event.Posted(by, Millis(0), SendId(sendId), Content.Plain(text))

  private val log =
    Seq(posted(alma, "a1", "one"), posted(bo, "b1", "two"), posted(alma, "a2", "three"))
      .foldLeft(ChannelLog())((log, event) => log.add(event)._1)

  private def nrs(entries: Vector[Entry]): Vector[Long] = entries.map(_.nr.value)

  test("familyChannel: entries are numbered from 1 in the order they are added"):
    assertEquals(log.entries.map(_.nr), Vector(1L, 2L, 3L).map(EntryNr(_)))
    assertEquals(log.lastNr, EntryNr(3))
    assertEquals(ChannelLog().lastNr, EntryNr(0))

  test("savedHistory: a client gets what it has missed, and nothing more"):
    assertEquals(nrs(log.after(EntryNr(1), 10)), Vector(2L, 3L))
    assertEquals(nrs(log.after(EntryNr(0), 10)), Vector(1L, 2L, 3L))
    assertEquals(nrs(log.after(EntryNr(3), 10)), Vector.empty)

  test("savedHistory: a client that has missed a lot gets the oldest first, and can ask for more"):
    assertEquals(nrs(log.after(EntryNr(0), 2)), Vector(1L, 2L))
    assertEquals(nrs(log.after(EntryNr(2), 2)), Vector(3L))

  test("savedHistory: a new client gets the latest entries, in order"):
    assertEquals(nrs(log.latest(2)), Vector(2L, 3L))
    assertEquals(nrs(log.latest(10)), Vector(1L, 2L, 3L))

  test("scrollHistory: a client can read backwards, and gets the entries in order"):
    assertEquals(nrs(log.before(EntryNr(3), 1)), Vector(2L))
    assertEquals(nrs(log.before(EntryNr(3), 10)), Vector(1L, 2L))
    assertEquals(nrs(log.before(EntryNr(1), 10)), Vector.empty)

  test("savedHistory: strange numbers from a client do no harm"):
    assertEquals(nrs(log.after(EntryNr(Long.MinValue), 10)), Vector(1L, 2L, 3L))
    assertEquals(nrs(log.after(EntryNr(Long.MaxValue), 10)), Vector.empty)
    assertEquals(nrs(log.before(EntryNr(Long.MinValue), 10)), Vector.empty)
    assertEquals(nrs(log.before(EntryNr(Long.MaxValue), 10)), Vector(1L, 2L, 3L))
    for n <- Seq(0, -1, Int.MinValue) do
      assertEquals(log.latest(n) ++ log.after(EntryNr(0), n) ++ log.before(EntryNr(3), n), Vector.empty)

  test("savedHistory: a client never gets more than the server allows"):
    val long = (1 to Protocol.MaxNbrOfItems + 50).foldLeft(ChannelLog())((log, i) => log.add(posted(bo, s"b$i", "x"))._1)
    assertEquals(long.latest(Int.MaxValue).size, Protocol.MaxNbrOfItems)
    assertEquals(long.after(EntryNr(0), Int.MaxValue).size, Protocol.MaxNbrOfItems)
    assertEquals(long.before(long.lastNr, Int.MaxValue).size, Protocol.MaxNbrOfItems)

  test("familyChannel: a message that is sent again is found, also when another member has used the same sendId"):
    assertEquals(log.findPosted(alma, SendId("a1")).map(_.nr), Some(EntryNr(1)))
    assertEquals(log.findPosted(bo, SendId("a1")), None)
