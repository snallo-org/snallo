package snallo.server

import snallo.*
import java.net.ServerSocket
import java.nio.file.{Files, Path}

/** A server that can be stopped and started again, at the same address and with the same data. */
class TestServer:
  val dir: Path = Files.createTempDirectory("snallo-test")
  val port: Int =
    val socket = ServerSocket(0)
    try socket.getLocalPort finally socket.close()
  val config = Config(url = s"http://localhost:$port", port = port, dataDir = dir)

  private var running = Option.empty[(SnalloServer, EventStore)]
  /** What would have been sent. */
  @volatile var mails = Vector.empty[Mail]
  @volatile private var problem = Option.empty[Throwable]

  /** @param build another one than that of the web client is as if there was a new version of snallo */
  def start(build: String = Build.Id): Unit =
    val eventStore = EventStore.open(dir).orFail
    val store = StateStore(eventStore)
    val state = Admin(store, RealEnv).loadWithHelp().orFail
    val server = SnalloServer(config, state, store, RealEnv, SnalloServer.Limits(),
      onUnexpected = e => problem = Some(e), onFatal = e => problem = Some(e), sendMail = Some(mail => mails :+= mail), build = build)
    server.start()
    running = Some((server, eventStore))

  def stop(): Unit =
    for (server, eventStore) <- running do
      server.stop()
      eventStore.close()
    running = None
    problem.foreach(throw _)

  /** An invitation link for someone who is not invited to a channel. The server must not be running. */
  def adminLink(name: String): String =
    val eventStore = EventStore.open(dir).orFail
    try config.inviteLink(Admin(StateStore(eventStore), RealEnv).inviteAdmin(name).orFail) finally eventStore.close()

  /** The server must not be running. */
  def giveBranch(name: String, userId: String): Unit =
    val eventStore = EventStore.open(dir).orFail
    try { Admin(StateStore(eventStore), RealEnv).giveBranch(name, userId).orFail; () } finally eventStore.close()

  def delete(): Unit =
    try stop() finally TestServer.deleteAll(dir)

object TestServer:
  def deleteAll(dir: Path): Unit =
    val paths = Files.walk(dir)
    try paths.sorted(java.util.Comparator.reverseOrder()).forEach(p => { Files.deleteIfExists(p); () }) finally paths.close()
