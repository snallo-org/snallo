package snallo

class EventLogSuite extends munit.FunSuite:

  private val alma = SnallianId("m1")
  private val bo   = SnallianId("m2")

  private def snalled(by: SnallianId, sendId: String, text: String): Event =
    Event.Snalled(by, Millis(0), SendId(sendId), Content.Plain(text))

  private val log =
    Seq(snalled(alma, "a1", "one"), snalled(bo, "b1", "two"), snalled(alma, "a2", "three"))
      .foldLeft(EventLog())((log, event) => log.add(event)._1)

  private def nrs(entries: Vector[Entry]): Vector[Long] = entries.map(_.nr.value)

  test("familyChannel: entries are numbered from 1 in the order they are added"):
    assertEquals(log.entries.map(_.nr), Vector(1L, 2L, 3L).map(EntryNr(_)))
    assertEquals(log.lastNr, EntryNr(3))
    assertEquals(EventLog().lastNr, EntryNr(0))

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
    val long = (1 to Protocol.MaxNbrOfItems + 50).foldLeft(EventLog())((log, i) => log.add(snalled(bo, s"b$i", "x"))._1)
    assertEquals(long.latest(Int.MaxValue).size, Protocol.MaxNbrOfItems)
    assertEquals(long.after(EntryNr(0), Int.MaxValue).size, Protocol.MaxNbrOfItems)
    assertEquals(long.before(long.lastNr, Int.MaxValue).size, Protocol.MaxNbrOfItems)

  test("familyChannel: a snall that is sent again is found, also when another Snallian has used the same sendId"):
    assertEquals(log.findSnall(alma, SendId("a1")).map(_.nr), Some(EntryNr(1)))
    assertEquals(log.findSnall(bo, SendId("a1")), None)

  test("askForHelp: it is known who has written"):
    assertEquals(log.writers, Set(alma, bo))
    assert(log.hasSnallBy(bo) && !log.hasSnallBy(SnallianId("m3")))

  private def edited(nr: Long, text: String, at: Long) = Event.Edited(alma, Millis(at), EntryNr(nr), Content.Plain(text))

  test("editSnall, deleteSnall: nothing is left in the log of what a snall said before"):
    val events = Seq(edited(1, "uno", 5), edited(1, "ein", 6), edited(3, "tre", 7), Event.Deleted(alma, Millis(8), EntryNr(3)))
    val changed = events.foldLeft(log)((log, event) => log.add(event)._1)
    assertEquals(changed.snall(EntryNr(1)).map(s => (s.content, s.editedAt)), Some((Content.Plain("ein"), Some(Millis(6)))))
    assertEquals(changed.snall(EntryNr(2)), log.snall(EntryNr(2)))
    assertEquals(changed.snall(EntryNr(3)).map(s => (s.content, s.editedAt)), Some((Content.Deleted(Millis(8)), None)))
    assertEquals(changed.snall(EntryNr(4)), None)
    val texts = changed.entries.map(_.event).collect:
      case Event.Snalled(_, _, _, content, _) => content.textIfAny
      case Event.Edited(_, _, _, content)     => content.textIfAny
    assertEquals(texts.flatten.toSet, Set("ein", "two"))
    // The file has what each entry said when it was written.
    val inFile = log.entries ++ events.zipWithIndex.map((event, i) => Entry(EntryNr(i + 4), event))
    assertEquals(EventLog.fromFile(inFile), changed)

  /** What each entry said when it was written. */
  private def inFile(events: Event*): Vector[Entry] = events.toVector.zipWithIndex.map((event, i) => Entry(EntryNr(i + 1), event))

  private def textsIn(entries: Vector[Entry]): Vector[String] = entries.map(_.event).collect:
    case Event.Snalled(_, _, _, content, _) => content.textIfAny
    case Event.Edited(_, _, _, content)     => content.textIfAny
  .flatten

  test("purgeDeleted: each version is removed when it was replaced long enough ago, and what a snall says now is never removed"):
    val file = inFile(snalled(alma, "a1", "one"), snalled(alma, "a2", "two"), edited(1, "uno", 5), edited(1, "ein", 7), Event.Deleted(alma, Millis(9), EntryNr(2)))
    def textsAfter(until: Long) = textsIn(EventLog.purged(file, Millis(until)))
    assertEquals(EventLog.purged(file, Millis(4)), file)
    assertEquals(textsAfter(5).toSet, Set("uno", "two", "ein"))
    assertEquals(textsAfter(7).toSet, Set("two", "ein"))
    assertEquals(textsAfter(9).toSet, Set("ein"))
    EventLog.purged(file, Millis(9))(1).event match // who and when is left
      case Event.Snalled(by, at, _, content, _) => assertEquals((by, at, content), (alma, Millis(0), Content.Deleted(Millis(9))))
      case other => fail(s"unexpected: $other")

  test("purgeDeleted: nobody notices a purge, whatever has happened, and only what should be kept is left"):
    val random = scala.util.Random(20270101)
    for round <- 1 to 300 do
      // For each snall: when each of its texts was replaced, if it was. Each text is different.
      var replacedAt = Map.empty[String, Long]
      var now = Map.empty[Long, String]
      val events = (1 to random.between(1, 25)).toVector.map: nr =>
        val at = nr * 10L
        val open = now.keys.toVector.sorted
        if open.isEmpty || random.nextInt(3) == 0 then
          now += nr.toLong -> s"text$nr"
          Event.Snalled(alma, Millis(at), SendId(s"s$nr"), Content.Plain(s"text$nr"))
        else
          val snall = open(random.nextInt(open.size))
          replacedAt += now(snall) -> at
          if random.nextInt(3) == 0 then
            now -= snall
            Event.Deleted(alma, Millis(at), EntryNr(snall))
          else
            now += snall -> s"text$nr"
            edited(snall, s"text$nr", at)
      val file = inFile(events*)
      val until = random.nextInt(260).toLong
      val purged = EventLog.purged(file, Millis(until))
      assertEquals(EventLog.fromFile(purged), EventLog.fromFile(file), s"round $round")
      assertEquals(textsIn(purged).toSet, now.values.toSet ++ replacedAt.collect { case (text, at) if at > until => text }, s"round $round")
      assertEquals(EventLog.purged(purged, Millis(until)), purged, s"round $round")
      // It makes no difference if it also was purged earlier.
      val earlier = EventLog.purged(file, Millis(random.nextInt(until.toInt + 1).toLong))
      assertEquals(EventLog.purged(earlier, Millis(until)), purged, s"round $round")
