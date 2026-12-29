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
  private val alma = Snallian(SnallianId("m1"), "Åsa 😀", invitedBy = None)
  private val channel = Channel(ChannelId("c1"), "family")
  private val phone = Client(ClientId("d1"), alma.id, PublicKey("k1"))
  private val changes = Vector(
    Change.ChannelCreated(channel, at),
    Change.InviteCreated("h1", InviteFor.NewSnallian(alma.name, None), at),
    Change.SnallianJoined("h1", alma, phone, at),
    Change.InviteCreated("h2", InviteFor.NewClient(alma.id), at),
    Change.ClientJoined("h2", Client(ClientId("d2"), alma.id, PublicKey("k2")), at),
  )
  private def entry(nr: Int) =
    Entry(EntryNr(nr), Event.Snalled(alma.id, at, SendId(s"s$nr"), Content.Plain(s"line one\nline two \u2028 åäö 中文 $nr")))

  dirs.test("savedHistory: everything is back after a restart"): dir =>
    val entries = (1 to 3).map(entry).toVector
    withStore(dir): store =>
      val states = StateStore(store)
      assertEquals(states.load(), Right(State()))
      changes.foreach(states.save)
      entries.foreach(states.save(channel.id, _))
    withStore(dir): store =>
      val state = StateStore(store).load().orFail
      assertEquals(state.registry, changes.foldLeft(Registry())(_.updated(_)))
      assertEquals(state.registry.clients.size, 2)
      assertEquals(state.registry.openInvites.size, 0)
      assertEquals(state.logs, Map(channel.id -> EventLog(entries)))

  dirs.test("savedHistory: half a line after a crash is removed, and new entries can be added"): dir =>
    withStore(dir)(_.append("channel-c1", entry(1)))
    val file = dir.resolve("channel-c1.jsonl")
    for half <- Seq("{", Json.encode(entry(2))) do // also a whole value, if the newline is missing
      Files.writeString(file, half, APPEND)
      withStore(dir)(store => assertEquals(store.readAll[Entry]("channel-c1"), Right(Vector(entry(1)))))
    withStore(dir): store =>
      store.readAll[Entry]("channel-c1")
      store.append("channel-c1", entry(2))
      assertEquals(store.readAll[Entry]("channel-c1"), Right(Vector(entry(1), entry(2))))

  dirs.test("a damaged line in the middle stops the server, and says where it is"): dir =>
    withStore(dir)(_.append("channel-c1", entry(1)))
    Files.writeString(dir.resolve("channel-c1.jsonl"), "oops\n" + Json.encode(entry(3)) + "\n", APPEND)
    val result = withStore(dir)(_.readAll[Entry]("channel-c1"))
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
      withStore(shared)(_.append("channel-c1", entry(1)))
      val file = shared.resolve("channel-c1.jsonl")
      assertEquals(PosixFilePermissions.toString(Files.getPosixFilePermissions(file)), "rw-------")
    finally TestServer.deleteAll(shared)

  dirs.test("savedHistory: what is already in a file is never changed when more is added"): dir =>
    val file = dir.resolve("channel-c1.jsonl")
    for nr <- 1 to 5 do
      val before = if Files.exists(file) then Files.readString(file) else ""
      withStore(dir): store => // opened again each time, as after a restart
        store.readAll[Entry]("channel-c1")
        store.append("channel-c1", entry(nr))
      assertEquals(Files.readString(file), before + Json.encode(entry(nr)) + "\n")
