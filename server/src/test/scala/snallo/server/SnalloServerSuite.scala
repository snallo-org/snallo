package snallo.server

import snallo.*
import snallo.Json.given
import java.net.URI
import java.net.http.{HttpClient, WebSocket, WebSocketHandshakeException}
import java.nio.ByteBuffer
import java.nio.file.{Files, Path}
import java.time.Duration
import java.util.concurrent.{CompletionStage, ExecutionException, LinkedBlockingQueue, TimeUnit}
import scala.jdk.CollectionConverters.*

/** System tests: a real server on a free port, and clients that talk to it over the network. */
class SnalloServerSuite extends munit.FunSuite:

  private val http = HttpClient.newHttpClient()

  private class Client(port: Int, origin: Option[String] = None, from: Option[String] = None) extends WebSocket.Listener:
    /** False for a client that is still connected but takes no more notice, like a phone that has lost its network. */
    @volatile var isListening = true
    private val received = LinkedBlockingQueue[String]()
    private val text = StringBuilder()
    private val builder = http.newWebSocketBuilder().connectTimeout(Duration.ofSeconds(5))
    origin.foreach(builder.header("Origin", _))
    from.foreach(builder.header("X-Forwarded-For", _))
    val socket: WebSocket = builder.buildAsync(URI.create(s"ws://127.0.0.1:$port/ws"), this).get(10, TimeUnit.SECONDS)

    override def onText(ws: WebSocket, data: CharSequence, last: Boolean): CompletionStage[?] =
      text.append(data)
      if last then
        received.put(text.result())
        text.clear()
      if isListening then ws.request(1)
      null
    override def onPing(ws: WebSocket, payload: ByteBuffer): CompletionStage[?] = // the answer is sent by the JDK
      if isListening then ws.request(1)
      null
    override def onClose(ws: WebSocket, code: Int, reason: String): CompletionStage[?] = { received.put("closed"); null }
    override def onError(ws: WebSocket, error: Throwable): Unit = received.put("closed")

    def sendRaw(json: String): Unit = socket.sendText(json, true).get(5, TimeUnit.SECONDS)
    def send(message: ToServer): Unit = sendRaw(Json.encode(message))
    def nextRaw(): String = Option(received.poll(10, TimeUnit.SECONDS)).getOrElse(fail("no answer"))
    /** Fails if something else comes first, or if the connection is still open after a while. The WebSocket of the JDK does not always
      * notice that the server has closed the connection, if that happens right after a message. But then it cannot write for long.
      */
    def waitUntilClosed(): Unit =
      def canWrite = try { socket.sendPing(ByteBuffer.allocate(0)).get(5, TimeUnit.SECONDS); true } catch case _: ExecutionException => false
      val end = System.nanoTime() + 10_000_000_000L
      var answer = Option(received.poll(500, TimeUnit.MILLISECONDS))
      var isOpen = true
      while answer.isEmpty && isOpen do
        if System.nanoTime() > end then fail("still open")
        isOpen = canWrite
        answer = Option(received.poll(50, TimeUnit.MILLISECONDS))
      assertEquals(answer.getOrElse("closed"), "closed")
    def next(): ToClient =
      val json = nextRaw()
      Json.decode[ToClient](json).getOrElse(fail(s"unexpected: $json"))
    def ask(message: ToServer): ToClient = { send(message); next() }
    def isSilent: Boolean = received.poll(300, TimeUnit.MILLISECONDS) == null

    def challenge(): Challenge = ask(ToServer.Hello(Protocol.Version)) match
      case ToClient.Welcome(_, challenge, _, _, _) => challenge
      case other => fail(s"unexpected: $other")
    def accept(code: InviteCode, client: TestClient, name: String = "Alma"): ToClient.SignedIn =
      ask(ToServer.AcceptInvite(code, client.key, client.sign(challenge()), Some(Profile(UserId.from(name).get, name)))) match
        case in: ToClient.SignedIn => { nextOwnClients(); in }
        case other => fail(s"unexpected: $other")
    /** It always comes after SignedIn. */
    private def nextOwnClients(): Unit = next() match
      case _: ToClient.OwnClients => ()
      case other => fail(s"unexpected: $other")
    /** The next message that has entries, since there can be others in between. */
    def nextEntries(): ToClient.Entries = next() match
      case entries: ToClient.Entries => entries
      case _                         => nextEntries()
    def write(snall: ToServer.Snall): ToClient.Entries = { send(snall); nextEntries() }
    def signIn(id: ClientId, client: TestClient): ToClient =
      val answer = ask(ToServer.SignIn(id, client.sign(challenge())))
      if answer.isInstanceOf[ToClient.SignedIn] then nextOwnClients()
      answer

  private val directories = FunFixture[Path](
    setup = _ => Files.createTempDirectory("snallo-test"),
    teardown = dir =>
      Files.list(dir).forEach(Files.delete(_))
      Files.delete(dir),
  )

  private def config(dir: Path) = Config(isBehindProxy = true, url = "https://app.example.org", port = 0, dataDir = dir)

  private def withServer[A](
    dir: Path,
    limits: SnalloServer.Limits = SnalloServer.Limits(),
    env: Env = RealEnv,
    onUnexpected: Throwable => Unit = throw _,
    purgeAfterDays: Int = Protocol.PurgeAfterDays,
  )(use: Int => A): A =
    val eventStore = EventStore.open(dir).orFail
    val store = StateStore(eventStore)
    val state = Admin(store, RealEnv).loadWithHelp().orFail
    @volatile var fatal = Option.empty[Throwable]
    val server = SnalloServer(config(dir).copy(purgeAfterDays = purgeAfterDays), state, store, env, limits, onUnexpected, onFatal = e => fatal = Some(e))
    server.start()
    try use(server.port)
    finally
      server.stop()
      eventStore.close()
      fatal.foreach(throw _)

  private def inviteAdmin(dir: Path, name: String): InviteCode =
    val eventStore = EventStore.open(dir).orFail
    try Admin(StateStore(eventStore), RealEnv).inviteAdmin(name).orFail finally eventStore.close()

  private def helpIn(in: ToClient.SignedIn): LeafId = in.leaves.find(_.path == Tree.Help).get.id

  /** A new channel in one's own branch. */
  private def create(owner: Client, path: String): LeafId =
    owner.send(ToServer.CreateLeaf(snallo.Path.read(path).get, LeafType.Channel))
    Iterator.continually(owner.next()).collectFirst { case ToClient.LeafChanged(leaf) => leaf.id }.get

  private def invite(owner: Client, leaf: LeafId, name: String): InviteCode = owner.ask(ToServer.Invite(leaf, name)) match
    case ToClient.Invited(_, code) => code
    case other => fail(s"unexpected: $other")

  private def snall(leaf: LeafId, sendId: String, text: String): ToServer.Snall =
    new ToServer.Snall(leaf, SendId(sendId), Content.Plain(text))

  private def texts(message: ToClient): Seq[String] = message match
    case ToClient.Entries(_, entries, _) => entries.map(_.event).collect { case Event.Snalled(_, _, _, Content.Plain(s), _) => s }
    case other => fail(s"unexpected: $other")

  directories.test("sendAndReceive, inviteToChannel: what a member writes is shown to the others in the channel, and to nobody else"): dir =>
    val (code, other) = (inviteAdmin(dir, "Alma"), inviteAdmin(dir, "Eve"))
    withServer(dir): port =>
      val (alma, bo, eve) = (Client(port), Client(port), Client(port))
      alma.accept(code, TestClient())
      eve.accept(other, TestClient(), "Eve")
      val family = create(alma, "/snallian/alma/family")
      bo.accept(invite(alma, family, "Bo"), TestClient(), "Bo")
      alma.send(snall(family, "1", "Hej på dig 😀 中文"))
      assertEquals(texts(alma.nextEntries()), Seq("Hej på dig 😀 中文"))
      assertEquals(texts(bo.nextEntries()), Seq("Hej på dig 😀 中文"))
      assert(eve.isSilent)

  directories.test("noteToSelf: a note to oneself is still there after a restart, and nobody else gets it"): dir =>
    val (code, other) = (inviteAdmin(dir, "Alma"), inviteAdmin(dir, "Eve"))
    val phone = TestClient()
    val (me, client) = withServer(dir): port =>
      val (alma, eve) = (Client(port), Client(port))
      eve.accept(other, TestClient(), "Eve")
      val in = alma.accept(code, phone)
      val me = in.leaves.find(_.path.text == "/snallian/alma/me").get.id
      alma.write(snall(me, "1", "köp mjölk"))
      assertEquals(eve.ask(ToServer.ReadLatest(me, 10)), ToClient.Failed(Reason.UnknownLeaf, None))
      (me, in.client)
    withServer(dir): port =>
      val alma = Client(port)
      alma.signIn(client, phone)
      assertEquals(texts(alma.ask(ToServer.ReadLatest(me, 10))), Seq("köp mjölk"))

  directories.test("comeBackLater: snalls written while a client was away are there, also after a restart"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val bosCode = inviteAdmin(dir, "Bo")
    val (almasPhone, bosPhone) = (TestClient(), TestClient())
    val (family, almaId, boId) = withServer(dir): port =>
      val (alma, bo) = (Client(port), Client(port))
      val almaIn = alma.accept(code, almasPhone)
      val boIn = bo.accept(bosCode, bosPhone, "Bo")
      bo.socket.abort()
      for i <- 1 to 3 do alma.write(snall(helpIn(almaIn), s"$i", s"nr $i"))
      (helpIn(almaIn), almaIn.client, boIn.client)
    withServer(dir): port =>
      val bo = Client(port)
      assert(bo.signIn(boId, bosPhone).isInstanceOf[ToClient.SignedIn])
      assertEquals(texts(bo.ask(ToServer.ReadAfter(family, EntryNr(1), 50))), Seq("nr 2", "nr 3"))
      val alma = Client(port)
      assert(alma.signIn(almaId, almasPhone).isInstanceOf[ToClient.SignedIn])
      assertEquals(texts(alma.ask(ToServer.ReadLatest(family, 1))), Seq("nr 3"))

  directories.test("linkWorksOnce: a used link does not let anyone in, also after a restart"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir)(port => Client(port).accept(code, TestClient()))
    withServer(dir): port =>
      val (eve, client) = (Client(port), TestClient())
      val answer = eve.ask(ToServer.AcceptInvite(code, client.key, client.sign(eve.challenge()), None))
      assertEquals(answer, ToClient.Failed(Reason.BadInvite, None))

  directories.test("strangerIsRefused: a client without an accepted key can neither read nor write, nor listen"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir): port =>
      val (alma, eve) = (Client(port), Client(port))
      val family = helpIn(alma.accept(code, TestClient()))
      assertEquals(eve.ask(ToServer.ReadLatest(family, 10)), ToClient.Failed(Reason.NotSignedIn, None))
      assertEquals(eve.ask(snall(family, "1", "hi")), ToClient.Failed(Reason.NotSignedIn, Some(SendId("1"))))
      alma.write(snall(family, "1", "secret"))
      assert(eve.isSilent)

  directories.test("strangerIsRefused: a web page from another place cannot connect"): dir =>
    withServer(dir): port =>
      Client(port, origin = Some("https://app.example.org")).challenge()
      for bad <- Seq("https://evil.example.org", "http://app.example.org", "null") do
        val error = intercept[ExecutionException](Client(port, origin = Some(bad)))
        error.getCause match
          case e: WebSocketHandshakeException => assertEquals(e.getResponse.statusCode, 403)
          case other => fail(s"unexpected: $other")

  directories.test("the longest allowed snall gets through, and nonsense and too much text do no harm"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir): port =>
      val alma = Client(port)
      val family = helpIn(alma.accept(code, TestClient()))
      for (longest, i) <- Seq("a", "中", "\u0001").map(_ * Protocol.MaxTextLength).zipWithIndex do
        assertEquals(texts(alma.write(snall(family, s"$i", longest))), Seq(longest))
      for bad <- Seq("", "hello", "null", """{"type":"Dance"}""", "[" * 10000) do
        alma.sendRaw(bad)
        assertEquals(alma.next(), ToClient.Failed(Reason.BadMessage, None))
      val eve = Client(port)
      eve.sendRaw("x" * (SnalloServer.MaxMessageBytes + 1))
      eve.waitUntilClosed()
      val mallory = Client(port)
      mallory.socket.sendBinary(ByteBuffer.wrap(Array[Byte](1, 2, 3)), true)
      mallory.waitUntilClosed()
      assertEquals(texts(alma.write(snall(family, "last", "still here"))), Seq("still here"))

  directories.test("a quiet Snallian stays connected, but someone who does not sign in is disconnected"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val quick = SnalloServer.Limits(tick = Duration.ofMillis(200), idle = Duration.ofMillis(1000), signIn = Duration.ofMillis(800))
    withServer(dir, quick): port =>
      val (alma, eve) = (Client(port), Client(port))
      val family = helpIn(alma.accept(code, TestClient()))
      eve.waitUntilClosed()
      Thread.sleep(2500)
      assertEquals(texts(alma.write(snall(family, "1", "still here"))), Seq("still here"))

  directories.test("a signed-in client that no longer answers is disconnected"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val quick = SnalloServer.Limits(tick = Duration.ofMillis(200), idle = Duration.ofMillis(1000))
    withServer(dir, quick): port =>
      val alma = Client(port)
      alma.accept(code, TestClient())
      alma.isListening = false // it may still answer one ping
      Thread.sleep(2500)
      alma.isListening = true
      alma.socket.request(1)
      alma.waitUntilClosed()

  directories.test("smallFootprint: a Snallian who asks for much but does not read the answers gets no more of them"): dir =>
    val (code, code2) = (inviteAdmin(dir, "Alma"), inviteAdmin(dir, "Bo"))
    withServer(dir): port =>
      val alma = Client(port)
      val client = TestClient()
      val in = alma.accept(code, client)
      val family = helpIn(in)
      for i <- 1 to Protocol.MaxNbrOfItems do alma.write(snall(family, s"$i", "中" * Protocol.MaxTextLength))
      def usedMemory(): Long = { System.gc(); Runtime.getRuntime.totalMemory - Runtime.getRuntime.freeMemory }
      val before = usedMemory()
      val greedy = Client(port)
      greedy.accept(code2, TestClient(), "Bo")
      greedy.isListening = false
      for _ <- 1 to 300 do greedy.send(ToServer.ReadLatest(family, Protocol.MaxNbrOfItems))
      Thread.sleep(1000)
      val growth = (usedMemory() - before) / 1_000_000
      assert(growth < 150, s"$growth MB") // all the answers together are 700 MB

  private def status(connect: => Any): Int =
    intercept[ExecutionException](connect).getCause match
      case e: WebSocketHandshakeException => e.getResponse.statusCode
      case other => fail(s"unexpected: $other")

  directories.test("tooManyConnections: one address cannot use up the server, and others are not affected"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir, SnalloServer.Limits(connectionsPerPlace = 3)): port =>
      val greedy = Seq.fill(3)(Client(port, from = Some("192.0.2.1")))
      greedy.foreach(_.challenge())
      // What the client says itself comes first, and what the proxy adds comes last.
      assertEquals(status(Client(port, from = Some("198.51.100.7, 192.0.2.1"))), 429)
      Client(port, from = Some("198.51.100.7")).accept(code, TestClient())
      greedy.head.socket.abort()
      TestBrowser.waitUntil("there is room again"):
        try { Client(port, from = Some("192.0.2.1")).challenge(); true } catch case _: ExecutionException => false

  directories.test("tooManyAttempts: someone who guesses has to wait, and others are not affected"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir, SnalloServer.Limits(failuresPerPlace = 3, failurePeriod = Duration.ofSeconds(2))): port =>
      val from = Some("2001:db8:1:2::1")
      val (inside, eve, client) = (Client(port, from = from), Client(port, from = from), TestClient())
      inside.accept(code, TestClient())
      for _ <- 1 to 3 do
        val answer = eve.ask(ToServer.AcceptInvite(InviteCode("guess"), client.key, client.sign(eve.challenge()), None))
        assertEquals(answer, ToClient.Failed(Reason.BadInvite, None))
      eve.waitUntilClosed()
      assertEquals(status(Client(port, from = Some("2001:db8:1:2:ffff::9"))), 429) // the same home
      Client(port, from = Some("2001:db8:1:3::1")).challenge()
      invite(inside, create(inside, "/snallian/alma/family"), "Bo") // a Snallian who is in stays in
      Thread.sleep(2100)
      Client(port, from = from).challenge()

  directories.test("familyChannel: many clients that write at the same time all get everything, in the same order"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val (nbrOfClients, nbrOfSnalls) = (10, 20)
    withServer(dir): port =>
      val alma = Client(port)
      alma.accept(code, TestClient())
      val family = create(alma, "/snallian/alma/family")
      val clients = (1 to nbrOfClients).map: i =>
        val client = Client(port)
        client.accept(invite(alma, family, s"Snallian $i"), TestClient(), s"Snallian $i")
        while !client.isSilent do () // told about the others
        while !alma.isSilent do ()
        client
      val writers = clients.zipWithIndex.map: (client, i) =>
        Concurrent.run(s"writer $i")((1 to nbrOfSnalls).foreach(j => client.send(snall(family, s"$j", s"$i-$j"))))
      writers.foreach(_.join())
      val seen = clients.map: client =>
        Iterator.continually(client.next()).collect { case e: ToClient.Entries => e }
          .take(nbrOfClients * nbrOfSnalls).flatMap(_.entries).toVector
      assertEquals(seen.head.map(_.nr.value), (1L to nbrOfClients * nbrOfSnalls).toVector)
      seen.foreach(s => assertEquals(s, seen.head))

  directories.test("savedHistory: if a snall cannot be saved, nobody is told that it was, and the server gives up"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val eventStore = EventStore.open(dir).orFail
    val store = StateStore(eventStore)
    val state = Admin(store, RealEnv).loadWithHelp().orFail
    val gaveUp = Concurrent.MutableLatch()
    val server = SnalloServer(config(dir), state, store, RealEnv, SnalloServer.Limits(), throw _, onFatal = _ => gaveUp.setTrue())
    server.start()
    try
      val alma = Client(server.port)
      val family = helpIn(alma.accept(code, TestClient()))
      alma.write(snall(family, "1", "saved"))
      eventStore.close() // writing now fails
      Files.delete(dir.resolve("registry.jsonl"))
      Files.delete(dir.resolve(s"leaf-${family.value}.jsonl"))
      Files.createDirectory(dir.resolve(s"leaf-${family.value}.jsonl"))
      alma.send(snall(family, "2", "lost"))
      gaveUp.waitUntilTrue()
      assert(alma.isSilent)
    finally server.stop()

  directories.test("purgedIsGone: after the number of days that is set, a deleted text is nowhere on the disk, also if the server has been off"): dir =>
    val code = inviteAdmin(dir, "Alma")
    @volatile var daysLater = 0.0
    val env = new Env:
      export RealEnv.{newId, newSecret, newDigits, hash, isSigned}
      def now() = Millis(RealEnv.now().value + (daysLater * 24 * 60 * 60 * 1000).toLong)
    val often = SnalloServer.Limits(tick = Duration.ofMillis(20), purge = Duration.ofMillis(20))
    def onDisk(text: String) =
      val files = Files.newDirectoryStream(dir, "*.jsonl") // the server may be replacing one of them right now
      try files.asScala.exists(Files.readString(_).contains(text)) finally files.close()
    def delete(client: Client, leaf: LeafId, nr: Int) =
      client.send(ToServer.DeleteSnall(leaf, EntryNr(nr)))
      client.nextEntries()
    val phone = TestClient()
    val (help, id) = withServer(dir, often, env, purgeAfterDays = 7): port =>
      val alma = Client(port)
      assertEquals(alma.ask(ToServer.Hello(Protocol.Version)).asInstanceOf[ToClient.Welcome].purgeAfterDays, 7)
      val in = alma.accept(code, phone)
      val help = helpIn(in)
      for (text, i) <- Seq("first", "second", "third").zipWithIndex do alma.write(snall(help, s"$i", text))
      delete(alma, help, 1)
      daysLater = 6.9
      Thread.sleep(200)
      assert(onDisk("first"))
      delete(alma, help, 2)
      daysLater = 7.1
      val end = System.nanoTime() + 10_000_000_000L
      while onDisk("first") do
        if System.nanoTime() > end then fail("still on the disk")
        Thread.sleep(20)
      assert(onDisk("second"))
      assertEquals(texts(alma.write(snall(help, "4", "fourth"))), Seq("fourth")) // everything goes on as usual
      (help, in.client)
    daysLater = 14
    withServer(dir, env = env, purgeAfterDays = 7): port => // with the usual limits, so it is done when the server starts
      val alma = Client(port)
      alma.signIn(id, phone)
      assert(!onDisk("second") && onDisk("third") && onDisk("fourth"))
      assertEquals(texts(alma.ask(ToServer.ReadLatest(help, 10))), Seq("third", "fourth"))

  directories.test("newPhone: a Snallian who has lost the only phone is the same Snallian on the new one"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val before = withServer(dir)(port => Client(port).accept(code, TestClient()))
    val eventStore = EventStore.open(dir).orFail
    val admin = Admin(StateStore(eventStore), RealEnv)
    val newCode = try admin.inviteClient("alma").orFail finally eventStore.close()
    withServer(dir): port =>
      val after = Client(port).accept(newCode, TestClient())
      assertEquals(after.snallian, before.snallian)
      assertEquals(after.snallians, before.snallians)
      assertNotEquals(after.client, before.client)

  directories.test("topBranch: a branch is given once, to someone who exists, and not with any name"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir)(port => Client(port).accept(code, TestClient()))
    def give(name: String, userId: String) =
      val eventStore = EventStore.open(dir).orFail
      try Admin(StateStore(eventStore), RealEnv).giveBranch(name, userId) finally eventStore.close()
    for (name, userId) <- Seq("friends" -> "bo", "snallo" -> "alma", "Å" -> "alma") do assert(give(name, userId).isLeft, name)
    assertEquals(give("friends", "alma"), Right(snallo.Path("friends")))
    assert(give("friends", "alma").isLeft)

  directories.test("topBranch: a branch can be moved and taken back, and listed also while the server is running"): dir =>
    val (almasCode, bosCode) = (inviteAdmin(dir, "Alma"), inviteAdmin(dir, "Bo"))
    withServer(dir): port =>
      Client(port).accept(almasCode, TestClient())
      Client(port).accept(bosCode, TestClient(), "Bo")
    def admin[A](use: Admin => Either[String, A]) =
      val eventStore = EventStore.open(dir).orFail
      try use(Admin(StateStore(eventStore), RealEnv)) finally eventStore.close()
    def list() = Admin.describeBranches(StateStore.peekRegistry(dir).orFail).map(_.replaceAll("since: [0-9-]{10}", "since: x"))
    assertEquals(list(), Seq.empty)
    for name <- Seq("friends", "football") do admin(_.giveBranch(name, "alma")).orFail
    assert(admin(_.moveBranch("other", "bo")).isLeft)
    assert(admin(_.moveBranch("friends", "nobody")).isLeft)
    admin(_.moveBranch("friends", "bo")).orFail
    withServer(dir)(_ => assertEquals(list(), Seq("/football  owner: alma  since: x  channels: 0", "/friends  owner: bo  since: x  channels: 0")))
    admin(_.takeBranch("football")).orFail
    assert(admin(_.takeBranch("football")).isLeft)
    java.nio.file.Files.writeString(dir.resolve("registry.jsonl"), "{\"half", java.nio.file.StandardOpenOption.APPEND)
    assertEquals(list(), Seq("/friends  owner: bo  since: x  channels: 0"))

  directories.test("createAndRead: snalls can be read as the latest, after and before a number"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir): port =>
      val alma = Client(port)
      val family = helpIn(alma.accept(code, TestClient()))
      assertEquals(texts(alma.ask(ToServer.ReadLatest(family, 10))), Seq())
      for i <- 1 to 5 do assertEquals(texts(alma.write(snall(family, s"$i", s"nr $i"))), Seq(s"nr $i"))
      assertEquals(texts(alma.ask(ToServer.ReadLatest(family, 2))), Seq("nr 4", "nr 5"))
      assertEquals(texts(alma.ask(ToServer.ReadAfter(family, EntryNr(1), 2))), Seq("nr 2", "nr 3"))
      assertEquals(texts(alma.ask(ToServer.ReadBefore(family, EntryNr(4), 2))), Seq("nr 2", "nr 3"))
      assertEquals(texts(alma.ask(ToServer.ReadBefore(family, EntryNr(1), 2))), Seq())

  directories.test("sendAgainOnce: a snall that is sent twice is saved once, also after a restart in between"): dir =>
    val code = inviteAdmin(dir, "Alma")
    val phone = TestClient()
    val (family, client) = withServer(dir): port =>
      val alma = Client(port)
      val in = alma.accept(code, phone)
      alma.write(snall(helpIn(in), "1", "Hej!"))
      (helpIn(in), in.client)
    withServer(dir): port =>
      val alma = Client(port)
      alma.signIn(client, phone)
      assertEquals(texts(alma.write(snall(family, "1", "Hej!"))), Seq("Hej!"))
      assertEquals(texts(alma.ask(ToServer.ReadLatest(family, 10))), Seq("Hej!"))

  directories.test("addOwnClient: a Snallian adds a tablet, and both clients get new snalls"): dir =>
    val code = inviteAdmin(dir, "Alma")
    withServer(dir): port =>
      val (phone, tablet) = (Client(port), Client(port))
      val in = phone.accept(code, TestClient())
      val tabletCode = phone.ask(ToServer.InviteClient(in.snallian)) match
        case ToClient.Invited("Alma", code) => code
        case other => fail(s"unexpected: $other")
      assertEquals(tablet.accept(tabletCode, TestClient()).snallian, in.snallian)
      tablet.send(snall(helpIn(in), "1", "from the tablet"))
      for client <- Seq(phone, tablet) do assertEquals(texts(client.nextEntries()), Seq("from the tablet"))

  directories.test("oneErrorStopsNoOne: an unexpected error disconnects one client, and the others notice nothing"): dir =>
    val code = inviteAdmin(dir, "Alma")
    @volatile var isBroken = false
    @volatile var problems = Vector.empty[Throwable]
    val env = new Env:
      export RealEnv.{now, newId, newDigits, hash, isSigned}
      def newSecret() = if isBroken then throw IllegalStateException("a bug") else RealEnv.newSecret()
    withServer(dir, env = env, onUnexpected = e => problems :+= e): port =>
      val (alma, eve) = (Client(port), Client(port))
      val family = helpIn(alma.accept(code, TestClient()))
      isBroken = true
      eve.send(ToServer.Hello(Protocol.Version))
      eve.waitUntilClosed()
      assertEquals(problems.map(_.getMessage), Vector("a bug"))
      assertEquals(texts(alma.write(snall(family, "1", "still here"))), Seq("still here"))
      isBroken = false
      Client(port).challenge()

  directories.test("oneErrorStopsNoOne: a stranger cannot stop the server with deeply nested or broken text"): dir =>
    withServer(dir): port =>
      val eve = Client(port)
      for n <- Seq(100, 15000) do
        for bad <- Seq(s"""{"x":${"[" * n}${"]" * n},"type":"Hello","version":1}""", "[" * n + "]" * n, s"""{"type":"Hello","version":1,"x":${"[" * n}${"]" * n}}""", "{\"a\":" * (n / 5)) do
          eve.sendRaw(bad)
          eve.next()
      eve.challenge()
