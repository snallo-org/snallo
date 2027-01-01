package snallo.server

import snallo.*
import snallo.Json.given
import java.nio.file.{Files, Path}
import java.nio.file.StandardOpenOption.APPEND
import java.nio.file.attribute.PosixFilePermissions

class StoreSuite extends munit.FunSuite:

  private val dirs = FunFixture[Path](
    setup = _ => Files.createTempDirectory("snallo-test").resolve("data"),
    teardown = dir =>
      if Files.exists(dir) then Files.list(dir).forEach(Files.delete(_))
      Files.deleteIfExists(dir)
      Files.delete(dir.getParent),
  )

  private def withStore[A](dir: Path)(use: EventStore => A): A =
    val store = EventStore.open(dir).orFail
    try use(store) finally store.close()

  private val at = Millis(1798041600000L)
  private val alma = Snallian(SnallianId("m1"), UserId("asa"), "Åsa 😀")
  private val bo = Snallian(SnallianId("m2"), UserId("bo"), "Bo")
  private def leaf(id: String, path: String, owner: Snallian) =
    Leaf(LeafId(id), snallo.Path.read(path).get, LeafType.Channel, Some(owner.id), Seq(owner.id))
  private val (channel, me, bosMe) = (leaf("c1", "/snallian/asa/family", alma), leaf("c2", "/snallian/asa/me", alma), leaf("c3", "/snallian/bo/me", bo))
  private val direct = Leaf(LeafId("c4"), Tree.direct(bo.userId, alma.userId), LeafType.Channel, None, Seq(bo.id, alma.id))
  private val phone = Client(ClientId("d1"), alma.id, PublicKey("k1"))
  private val changes = Vector(
    Change.InviteCreated("h1", InviteFor.Person(alma.name, None, None), at),
    Change.SnallianJoined("h1", alma, None, phone, me, None, at),
    Change.LeafCreated(channel, at),
    Change.InviteCreated("h2", InviteFor.NewClient(alma.id), at),
    Change.ClientJoined("h2", Client(ClientId("d2"), alma.id, PublicKey("k2")), at),
    Change.InviteCreated("h3", InviteFor.Person("Bo", Some(alma.id), None), at),
    Change.SnallianJoined("h3", bo, Some(alma.id), Client(ClientId("d3"), bo.id, PublicKey("k3")), bosMe, None, at),
    Change.InviteCreated("h4", InviteFor.Person("Bo", Some(alma.id), Some(channel.id)), at),
    Change.MemberJoined("h4", channel.id, bo.id, at),
    Change.InviteCreated("h5", InviteFor.Group(alma.id, channel.id, 40, Some(InviteCode("k5"))), at),
    Change.InviteClosed("h5", at),
    Change.TopBranchGiven(snallo.Path("friends"), alma.id, at),
    Change.TopBranchGiven(snallo.Path("others"), bo.id, at),
    Change.TopBranchTakenBack(snallo.Path("others"), at),
    Change.LeafMoved(channel.id, snallo.Path.read("/snallian/asa/cousins").get, at),
    Change.DirectAsked(DirectQuestion(alma.id, bo.id), at),
    Change.DirectDeclined(DirectQuestion(alma.id, bo.id), at),
    Change.DirectAsked(DirectQuestion(bo.id, alma.id), at),
    Change.DirectAccepted(DirectQuestion(bo.id, alma.id), direct, at),
    Change.DirectClosed(direct.id, bo.id, at),
    Change.DirectClosed(direct.id, alma.id, at),
    Change.DirectOpened(direct.id, bo.id, at),
  )
  private def entry(nr: Int) =
    Entry(EntryNr(nr), Event.Snalled(alma.id, at, SendId(s"s$nr"), Content.Plain(s"line one\nline two \u2028 åäö 中文 $nr")))
  private val saidYes = Entry(EntryNr(1), Event.SaidYes(alma.id, at))
  private val moved = Entry(EntryNr(3), Event.Moved(alma.id, at, snallo.Path("a"), snallo.Path("b")))

  dirs.test("savedHistory: everything is back after a restart"): dir =>
    val entries = (1 to 2).map(entry).toVector :+ moved
    withStore(dir): store =>
      val states = StateStore(store)
      assertEquals(states.load(), Right(State()))
      changes.foreach(states.save)
      entries.foreach(states.save(channel.id, _))
      states.save(direct.id, saidYes)
      for (leaf, nr) <- Seq(channel.id -> 1, channel.id -> 2, me.id -> 7, LeafId("gone") -> 1) do
        states.save(BookmarkMoved(alma.id, leaf, EntryNr(nr)))
    withStore(dir): store =>
      val state = StateStore(store).load().orFail
      assertEquals(state.registry, changes.foldLeft(Registry())(_.updated(_)))
      assertEquals(state.registry.clients.size, 3)
      assertEquals(state.registry.leaves(channel.id).members, Seq(alma.id, bo.id))
      assertEquals(state.registry.leaves(channel.id).earlierPaths, Seq(channel.path))
      assertEquals(state.registry.leaves(direct.id).closedBy, Seq(alma.id))
      assertEquals(state.registry.openInvites.size, 0)
      assertEquals(state.bookmarks, Map(alma.id -> Map(channel.id -> EntryNr(2), me.id -> EntryNr(0)))) // not further than there is
      assertEquals(state.logs, Map(channel.id -> EventLog(entries), me.id -> EventLog(), bosMe.id -> EventLog(), direct.id -> EventLog(Vector(saidYes))))

  dirs.test("editSnall, deleteSnall: snalls are still changed after a restart, and the file is only added to"): dir =>
    val edited = Entry(EntryNr(3), Event.Edited(alma.id, at, EntryNr(1), Content.Plain("new")))
    val deleted = Entry(EntryNr(4), Event.Deleted(alma.id, at, EntryNr(2)))
    withStore(dir): store =>
      val states = StateStore(store)
      changes.foreach(states.save)
      Seq(entry(1), entry(2), edited, deleted).foreach(states.save(channel.id, _))
    withStore(dir): store =>
      val log = StateStore(store).load().orFail.logs(channel.id)
      assertEquals((1 to 2).map(nr => log.snall(EntryNr(nr)).get.content), Seq(Content.Plain("new"), Content.Deleted(at)))
      assertEquals(store.readAll[Entry](s"leaf-${channel.id.value}"), Right(Vector(entry(1), entry(2), edited, deleted)))

  dirs.test("purgeDeleted: old texts are gone from the file, more can be added, and everything else is as before"): dir =>
    def day(nr: Int) = Millis(at.value + nr * 24L * 60 * 60 * 1000)
    def says(nr: Int, text: String) = Entry(EntryNr(nr), Event.Snalled(alma.id, day(nr), SendId(s"s$nr"), Content.Plain(text)))
    val entries = Vector(says(1, "misspeled"), says(2, "unkind"), says(3, "kind"),
      Entry(EntryNr(4), Event.Edited(alma.id, day(4), EntryNr(1), Content.Plain("misspelled"))),
      Entry(EntryNr(5), Event.Deleted(alma.id, day(5), EntryNr(2))))
    val file = dir.resolve(s"leaf-${channel.id.value}.jsonl")
    withStore(dir): store =>
      val states = StateStore(store)
      changes.foreach(states.save)
      entries.foreach(states.save(channel.id, _))
      states.save(me.id, entry(1))
      val before = states.load().orFail
      val (oldFile, otherFile) = (Files.readString(file), Files.readString(dir.resolve(s"leaf-${me.id.value}.jsonl")))
      def purge(until: Millis) = states.purge(before.logs, until)
      purge(day(3))
      assertEquals(Files.readString(file), oldFile)
      purge(day(4))
      assert(!Files.readString(file).contains("misspeled") && Files.readString(file).contains("unkind"))
      purge(day(5))
      assert(!Files.readString(file).contains("unkind"))
      assertEquals(states.load(), Right(before))
      val modified = Files.getLastModifiedTime(file)
      purge(day(5)) // nothing more to do, so the file is left alone
      assertEquals(Files.getLastModifiedTime(file), modified)
      assertEquals(Files.readString(dir.resolve(s"leaf-${me.id.value}.jsonl")), otherFile)
      states.save(channel.id, says(6, "more"))
    withStore(dir): store =>
      val log = StateStore(store).load().orFail.logs(channel.id)
      assertEquals(log, EventLog.fromFile(entries :+ says(6, "more")))
    assertEquals(PosixFilePermissions.toString(Files.getPosixFilePermissions(file)), "rw-------")

  dirs.test("purgeDeleted: what the server was writing when it was stopped does not stay on the disk"): dir =>
    withStore(dir)(_.append("leaf-c1", entry(1)))
    Files.writeString(dir.resolve("leaf-c1.new"), "half")
    withStore(dir): store =>
      assert(!Files.exists(dir.resolve("leaf-c1.new")))
      assertEquals(store.readAll[Entry]("leaf-c1"), Right(Vector(entry(1))))

  dirs.test("mailAddress: an address that is removed or replaced does not stay on the disk"): dir =>
    val (alma, bo) = (SnallianId("m1"), SnallianId("m2"))
    withStore(dir): store =>
      val states = StateStore(store)
      states.load()
      states.save(Seq(MailAddress(alma, "alma@example.org"), MailAddress(bo, "bo@example.org")))
      states.save(Seq(MailAddress(alma, "new@example.org")))
    Files.writeString(dir.resolve("mails.new"), "half") // the server stopped while it was writing
    withStore(dir): store =>
      val states = StateStore(store)
      assertEquals(states.load().orFail.mails, Map(alma -> "new@example.org"))
      states.save(Seq(MailAddress(alma, "last@example.org")))
      assertEquals(states.load().orFail.mails, Map(alma -> "last@example.org"))
    assert(!Files.exists(dir.resolve("mails.new")))
    assertEquals(Files.readString(dir.resolve("mails.jsonl")).linesIterator.size, 1)
    assertEquals(PosixFilePermissions.toString(Files.getPosixFilePermissions(dir.resolve("mails.jsonl"))), "rw-------")

  dirs.test("savedHistory: half a line after a crash is removed, and new entries can be added"): dir =>
    withStore(dir)(_.append("leaf-c1", entry(1)))
    val file = dir.resolve("leaf-c1.jsonl")
    for half <- Seq("{", Json.encode(entry(2))) do // also a whole value, if the newline is missing
      Files.writeString(file, half, APPEND)
      withStore(dir)(store => assertEquals(store.readAll[Entry]("leaf-c1"), Right(Vector(entry(1)))))
    withStore(dir): store =>
      store.readAll[Entry]("leaf-c1")
      store.append("leaf-c1", entry(2))
      assertEquals(store.readAll[Entry]("leaf-c1"), Right(Vector(entry(1), entry(2))))

  dirs.test("a damaged line in the middle stops the server, and says where it is"): dir =>
    withStore(dir)(_.append("leaf-c1", entry(1)))
    Files.writeString(dir.resolve("leaf-c1.jsonl"), "oops\n" + Json.encode(entry(3)) + "\n", APPEND)
    val result = withStore(dir)(_.readAll[Entry]("leaf-c1"))
    assert(result.left.exists(_.contains("line 2")), result)

  dirs.test("a missing entry stops the server"): dir =>
    withStore(dir): store =>
      val states = StateStore(store)
      changes.foreach(states.save)
      states.save(channel.id, entry(1))
      states.save(channel.id, entry(3))
      assert(states.load().isLeft)

  dirs.test("two servers cannot use the same directory"): dir =>
    withStore(dir)(_ => assert(EventStore.open(dir).isLeft))
    withStore(dir)(_ => ())

  dirs.test("the files can only be read by the user who runs the server"): dir =>
    withStore(dir)(_ => assertEquals(PosixFilePermissions.toString(Files.getPosixFilePermissions(dir)), "rwx------"))
    val shared = Files.createDirectory(dir.resolveSibling(s"${dir.getFileName}-shared"))
    Files.setPosixFilePermissions(shared, PosixFilePermissions.fromString("rwxr-xr-x"))
    try
      withStore(shared)(_.append("leaf-c1", entry(1)))
      val file = shared.resolve("leaf-c1.jsonl")
      assertEquals(PosixFilePermissions.toString(Files.getPosixFilePermissions(file)), "rw-------")
    finally TestServer.deleteAll(shared)

  dirs.test("savedHistory: what is already in a file is never changed when more is added"): dir =>
    val file = dir.resolve("leaf-c1.jsonl")
    for nr <- 1 to 5 do
      val before = if Files.exists(file) then Files.readString(file) else ""
      withStore(dir): store => // opened again each time, as after a restart
        store.readAll[Entry]("leaf-c1")
        store.append("leaf-c1", entry(nr))
      assertEquals(Files.readString(file), before + Json.encode(entry(nr)) + "\n")
