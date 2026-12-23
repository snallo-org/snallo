package snallo

class ChannelLogSuite extends munit.FunSuite:

  private val alma = MemberId("m1")
  private val bo   = MemberId("m2")

  private def posted(by: MemberId, sendId: String, text: String): Event =
    Event.Posted(by, Millis(0), SendId(sendId), Content.Plain(text))

  private val log =
    Seq(posted(alma, "a1", "one"), posted(bo, "b1", "two"), posted(alma, "a2", "three"))
      .foldLeft(ChannelLog())((log, event) => log.add(event)._1)

  test("familyChannel: entries are numbered from 1 in the order they are added"):
    assertEquals(log.entries.map(_.nr), Vector(1L, 2L, 3L).map(EntryNr(_)))
    assertEquals(log.lastNr, EntryNr(3))
    assertEquals(ChannelLog().lastNr, EntryNr(0))

  test("savedHistory: a client gets what it has missed, and nothing more"):
    assertEquals(log.after(EntryNr(1)).map(_.nr), Vector(EntryNr(2), EntryNr(3)))
    assertEquals(log.after(EntryNr(0)), log.entries)
    assertEquals(log.after(EntryNr(3)), Vector.empty)

  test("savedHistory: strange numbers from a client do no harm"):
    assertEquals(log.after(EntryNr(-5)), log.entries)
    assertEquals(log.after(EntryNr(Long.MinValue)), log.entries)
    assertEquals(log.after(EntryNr(Long.MaxValue)), Vector.empty)

  test("familyChannel: a message that is sent again is found, also when another member has used the same sendId"):
    assertEquals(log.findPosted(alma, SendId("a1")).map(_.nr), Some(EntryNr(1)))
    assertEquals(log.findPosted(bo, SendId("a1")), None)
