package snallo.server

object Main:
  val MinJavaVersion = 25

  private val usage =
    """Usage: [--config <file>] <command>
      |
      |  run                    start the server
      |  invite-admin <name>    print an invitation link for the first Snallian, or for someone else that no Snallian invites
      |  invite-client <userid> print an invitation link for a new client of a Snallian
      |  give-branch <name> <userid>  give a Snallian a branch at the top, such as /friends, to create channels in
      |  move-branch <name> <userid>  give the branch to another Snallian. Channels there keep their owners
      |  take-branch <name>     take the branch back, if there are no channels in it
      |  list-branches          list the branches that have been given, and their owners
      |  try-mail <address>     send a test mail
      |
      |Stop the server first, except for the last two. Settings are read from the given file, or from snallo.conf in the
      |current directory if there is one. All settings and their default values are in snallo.conf.example.""".stripMargin

  def main(args: Array[String]): Unit =
    val javaVersion = Runtime.version.feature
    if javaVersion < MinJavaVersion then exit(s"snallo needs Java $MinJavaVersion or later, but this is Java $javaVersion.")
    val result =
      try
        args.toSeq match
          case Seq("--config", file, command*) => perform(Some(java.nio.file.Path.of(file)), command)
          case command                         => perform(None, command)
      catch case e: java.io.IOException => Left(Problem.describe(e)) // for example if the port is already in use
    result.left.foreach(exit)

  private def perform(configFile: Option[java.nio.file.Path], command: Seq[String]): Either[String, Unit] =
    def withStore(use: (Config, StateStore) => Either[String, Unit]): Either[String, Unit] =
      for
        config     <- Config.load(configFile)
        eventStore <- EventStore.open(config.dataDir)
        _          <- try use(config, StateStore(eventStore)) finally eventStore.close()
      yield ()
    command match
      case Seq("run")                 => withStore((config, store) => run(config, store))
      case Seq("invite-admin", name)  => withStore((config, store) => printLink(config, Admin(store, RealEnv).inviteAdmin(name)))
      case Seq("invite-client", id)   => withStore((config, store) => printLink(config, Admin(store, RealEnv).inviteClient(id)))
      case Seq("give-branch", name, id) => withStore: (_, store) =>
        Admin(store, RealEnv).giveBranch(name, id).map(b => println(s"$id can now create channels in ${b.text}"))
      case Seq("move-branch", name, id) => withStore: (_, store) =>
        Admin(store, RealEnv).moveBranch(name, id).map(b => println(s"$id can now create channels in ${b.text}, and nobody else can"))
      case Seq("take-branch", name)   => withStore: (_, store) =>
        Admin(store, RealEnv).takeBranch(name).map(b => println(s"Nobody has ${b.text} now"))
      case Seq("list-branches")       => listBranches(configFile)
      case Seq("try-mail", address)   => tryMail(configFile, address)
      case _                          => Left(usage)

  private def printLink(config: Config, code: Either[String, snallo.InviteCode]): Either[String, Unit] =
    code.map(c => println(s"This link works once:\n${config.inviteLink(c)}"))

  private def listBranches(configFile: Option[java.nio.file.Path]): Either[String, Unit] =
    for
      config   <- Config.load(configFile)
      registry <- StateStore.peekRegistry(config.dataDir)
    yield
      val lines = Admin.describeBranches(registry)
      println(if lines.isEmpty then "No branches have been given." else lines.mkString("\n"))

  private def tryMail(configFile: Option[java.nio.file.Path], address: String): Either[String, Unit] =
    for
      config <- Config.load(configFile)
      mailer <- Mailer.open(config.mail)
      _      <- mailer.send(address, "Test från snallo", "Hej!\n\nsnallo can send mail. These letters should look right: å ä ö 😀\n")
    yield println(s"The mail server has accepted a mail to $address. See if it arrives, and if it ends up as spam.")

  /** Returns when the process is asked to stop. */
  private def run(config: Config, store: StateStore): Either[String, Unit] =
    for
      mailer <- if config.mail.isOn then Mailer.open(config.mail).map(Some(_)) else Right(None)
      state  <- Admin(store, RealEnv).loadWithHelp()
    yield
      val mails = mailer.map(MailQueue(_, config, onProblem = problem => System.err.println(s"A mail was not sent: $problem")))
      mails.foreach(_.start())
      val server = SnalloServer(config, state, store, RealEnv, SnalloServer.Limits(),
        onUnexpected = e => System.err.println(s"Unexpected error, one client was disconnected: ${Problem.describe(e)}"),
        onFatal = e =>
          System.err.println(s"The server has to stop: ${Problem.describe(e)}")
          Runtime.getRuntime.halt(1), // no shutdown hooks: they would wait for the thread that has failed
        sendMail = mails.map(m => m.put(_)),
      )
      server.start()
      Runtime.getRuntime.addShutdownHook(Thread(() => server.stop()))
      println(s"snallo is running at ${config.host}:${server.port} for ${config.url}, with data in ${config.dataDir.toAbsolutePath}")
      Thread.currentThread.join() // until the process is stopped; every line is already safe on disk by then

  private def exit(message: String): Nothing =
    System.err.println(message)
    sys.exit(1)
