package snallo.server

object Main:
  val MinJavaVersion = 25

  private val usage =
    """Usage:
      |  run                    start the server
      |  invite-admin <name>    print an invitation link for an admin
      |  invite-device <name>   print an invitation link for a new device of a member
      |
      |Stop the server before using the other commands. Environment variables, with their default values:
      |  SNALLO_URL=http://localhost:8080   where members find snallo
      |  SNALLO_HOST=127.0.0.1              the network address to listen on
      |  SNALLO_PORT=8080
      |  SNALLO_DATA=data                   the directory where everything is stored""".stripMargin

  def main(args: Array[String]): Unit =
    val javaVersion = Runtime.version.feature
    if javaVersion < MinJavaVersion then exit(s"snallo needs Java $MinJavaVersion or later, but this is Java $javaVersion.")
    val config = Config.from(sys.env).fold(exit, identity)
    try
      args.toSeq match
        case Seq("run")                 => run(config)
        case Seq("invite-admin", name)  => invite(config)(_.inviteAdmin(name))
        case Seq("invite-device", name) => invite(config)(_.inviteDevice(name))
        case _                          => exit(usage)
    catch
      case e: StoreError          => exit(e.getMessage)
      case e: java.io.IOException => exit(Problem.describe(e)) // for example if the port is already in use

  private def run(config: Config): Unit =
    val eventStore = EventStore(config.dataDir)
    val store = StateStore(eventStore)
    Admin(store, RealEnv).createFamilyChannelIfMissing()
    val server = SnalloServer(config, store, RealEnv, SnalloServer.Limits(),
      onUnexpected = e => System.err.println(s"Unexpected error, one client was disconnected: ${Problem.describe(e)}"),
      onFatal = e =>
        System.err.println(s"The server has to stop: ${Problem.describe(e)}")
        Runtime.getRuntime.halt(1), // no shutdown hooks: they would wait for the thread that has failed
    )
    server.start()
    Runtime.getRuntime.addShutdownHook(Thread(() => { server.stop(); eventStore.close() }))
    println(s"snallo is running at ${config.host}:${server.port} for ${config.url}, with data in ${config.dataDir.toAbsolutePath}")
    Thread.currentThread.join() // until the process is stopped

  private def invite(config: Config)(create: Admin => Either[String, snallo.InviteCode]): Unit =
    val eventStore = EventStore(config.dataDir)
    try create(Admin(StateStore(eventStore), RealEnv)) match
      case Right(code)   => println(s"This link works once:\n${config.inviteLink(code)}")
      case Left(problem) => exit(problem)
    finally eventStore.close()

  private def exit(message: String): Nothing =
    System.err.println(message)
    sys.exit(1)
