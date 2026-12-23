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
    val result =
      try
        args.toSeq match
          case Seq("run")                 => withStore((config, store) => run(config, store))
          case Seq("invite-admin", name)  => withStore((config, store) => printLink(config, Admin(store, RealEnv).inviteAdmin(name)))
          case Seq("invite-device", name) => withStore((config, store) => printLink(config, Admin(store, RealEnv).inviteDevice(name)))
          case _                          => Left(usage)
      catch case e: java.io.IOException => Left(Problem.describe(e)) // for example if the port is already in use
    result.left.foreach(exit)

  private def withStore(use: (Config, StateStore) => Either[String, Unit]): Either[String, Unit] =
    for
      config     <- Config.from(sys.env)
      eventStore <- EventStore.open(config.dataDir)
      _          <- try use(config, StateStore(eventStore)) finally eventStore.close()
    yield ()

  private def printLink(config: Config, code: Either[String, snallo.InviteCode]): Either[String, Unit] =
    code.map(c => println(s"This link works once:\n${config.inviteLink(c)}"))

  /** Returns when the process is asked to stop. */
  private def run(config: Config, store: StateStore): Either[String, Unit] =
    for state <- Admin(store, RealEnv).loadWithFamilyChannel() yield
      val server = SnalloServer(config, state, store, RealEnv, SnalloServer.Limits(),
        onUnexpected = e => System.err.println(s"Unexpected error, one client was disconnected: ${Problem.describe(e)}"),
        onFatal = e =>
          System.err.println(s"The server has to stop: ${Problem.describe(e)}")
          Runtime.getRuntime.halt(1), // no shutdown hooks: they would wait for the thread that has failed
      )
      server.start()
      Runtime.getRuntime.addShutdownHook(Thread(() => server.stop()))
      println(s"snallo is running at ${config.host}:${server.port} for ${config.url}, with data in ${config.dataDir.toAbsolutePath}")
      Thread.currentThread.join() // until the process is stopped; every line is already safe on disk by then

  private def exit(message: String): Nothing =
    System.err.println(message)
    sys.exit(1)
