package snallo.server

import snallo.*

class CoreSuite extends munit.FunSuite:
  import Effect.*, Reason.*

  /** A server without network and files. It remembers what has been saved, and sends messages to nowhere. */
  private class Fixture:
    private var count = 0L
    def wait(days: Double): Unit = count += (days * 24 * 60 * 60 * 1000).toLong
    private def next(): Long = { count += 1; count }
    private val core = Core(new Env:
      export Crypto.{hash, isSigned}
      def now() = Millis(next())
      def newId() = s"id${next()}"
      def newSecret() = s"secret${next()}"
    )
    var state = State()
    var saved = Vector.empty[Effect]

    private def keep(effects: Vector[Effect]): Vector[Effect] =
      saved ++= effects.filter { case _: (SaveChange | SaveEntry) => true; case _ => false }
      effects

    val family: ChannelId =
      val (s, effects) = core.createChannel(state, "family")
      state = s; keep(effects)
      state.registry.channels.keys.head

    def invite(inviteFor: InviteFor): InviteCode =
      val (s, effects, code) = core.invite(state, inviteFor)
      state = s; keep(effects)
      code

    def connect(): ConnectionId =
      val id = ConnectionId(next())
      state = core.opened(state, id)
      id

    def disconnect(id: ConnectionId): Unit = state = core.closed(state, id)

    def send(from: ConnectionId, message: ToServer): Vector[Effect] = sendAny(from, Some(message))

    def sendAny(from: ConnectionId, message: Option[ToServer]): Vector[Effect] =
      val (s, effects) = core.receive(state, from, message)
      state = s
      keep(effects)

    def answers(from: ConnectionId, message: ToServer): Vector[ToClient] =
      send(from, message).collect { case Send(`from`, m) => m }

    def challenge(from: ConnectionId): Challenge = answers(from, ToServer.Hello(Protocol.Version)) match
      case Vector(ToClient.Welcome(_, challenge)) => challenge
      case other => fail(s"unexpected: $other")

    def accept(code: InviteCode, client: TestClient): (ConnectionId, ToClient.SignedIn) =
      val c = connect()
      answers(c, ToServer.AcceptInvite(code, client.key, client.sign(challenge(c)))) match
        case Vector(signedIn: ToClient.SignedIn) => (c, signedIn)
        case other => fail(s"unexpected: $other")

    def newSnallian(name: String, invitedBy: Option[SnallianId]): (ConnectionId, ToClient.SignedIn) =
      accept(invite(InviteFor.NewSnallian(name, invitedBy)), TestClient())

    /** The registry that a restarted server would have. */
    def restored: Registry = saved.collect { case SaveChange(c) => c }.foldLeft(Registry())(_.updated(_))

  private def text(s: String) = Content.Plain(s)
  private def snall(channel: ChannelId, sendId: String, s: String) = ToServer.Snall(channel, SendId(sendId), text(s))

  private def isFailed(answers: Vector[ToClient], reason: Reason, sendId: Option[SendId] = None)(using munit.Location) =
    assertEquals(answers, Vector(ToClient.Failed(reason, sendId)))

  test("inviteLink: an invited person becomes a Snallian, and the others are told"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma", None)
    val (_, boIn) = f.newSnallian("Bo", Some(almaIn.snallian))
    assertEquals(boIn.snallians.map(_.name).toSet, Set("Alma", "Bo"))
    assertEquals(boIn.channels.map(_.name), Seq("family"))
    assertEquals(f.state.registry.snallians(boIn.snallian).invitedBy, Some(almaIn.snallian))

    val c = f.connect()
    val cia = TestClient()
    val code = f.invite(InviteFor.NewSnallian("Cia", Some(almaIn.snallian)))
    val effects = f.send(c, ToServer.AcceptInvite(code, cia.key, cia.sign(f.challenge(c))))
    val told = effects.collect { case Send(to, ToClient.SnallianJoined(m)) => to -> m.name }
    assert(told.contains(alma -> "Cia"))
    assert(!told.exists(_._1 == c))
    assert(effects.head.isInstanceOf[SaveChange], "saved before anyone is told")

  test("linkWorksOnce: a used, wrong or empty code is refused"):
    val f = Fixture()
    val code = f.invite(InviteFor.NewSnallian("Alma", None))
    f.accept(code, TestClient())
    for bad <- Seq(code, InviteCode("guess"), InviteCode("")) do
      val (c, d) = (f.connect(), TestClient())
      isFailed(f.answers(c, ToServer.AcceptInvite(bad, d.key, d.sign(f.challenge(c)))), BadInvite)
    assertEquals(f.state.registry.snallians.size, 1)

  test("inviteLink: a client that never got the answer can use its link again, but no other client can"):
    val f = Fixture()
    val phone = TestClient()
    val code = f.invite(InviteFor.NewSnallian("Alma", None))
    val (first, before) = f.accept(code, phone)
    f.disconnect(first)
    val savedBefore = f.saved
    val (_, after) = f.accept(code, phone)
    assertEquals(after, before)
    assertEquals(f.saved, savedBefore)
    assertEquals(f.restored, f.state.registry)
    val c = f.connect()
    // Someone else who knows both the code and the public key of the phone, but not the private key.
    isFailed(f.answers(c, ToServer.AcceptInvite(code, phone.key, TestClient().sign(f.challenge(c)))), BadSignature)

  test("inviteLink: an invitation can be used for a week, but a client that has joined is not affected"):
    val f = Fixture()
    val (used, inTime, tooLate) = (f.invite(InviteFor.NewSnallian("Alma", None)), f.invite(InviteFor.NewSnallian("Bo", None)), f.invite(InviteFor.NewSnallian("Cai", None)))
    val phone = TestClient()
    f.accept(used, phone)
    f.wait(days = 6.99)
    f.accept(inTime, TestClient())
    f.wait(days = 0.02)
    val (c, d) = (f.connect(), TestClient())
    isFailed(f.answers(c, ToServer.AcceptInvite(tooLate, d.key, d.sign(f.challenge(c)))), BadInvite)
    f.accept(used, phone)

  test("inviteLink: a failed signature does not use up the invitation"):
    val f = Fixture()
    val code = f.invite(InviteFor.NewSnallian("Alma", None))
    val (c, d) = (f.connect(), TestClient())
    f.challenge(c)
    isFailed(f.answers(c, ToServer.AcceptInvite(code, d.key, d.sign(Challenge("other")))), BadSignature)
    f.accept(code, d)

  test("inviteLink: only an admin can invite new snallians, and the name has to be valid"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma", None)
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian))
    isFailed(f.answers(bo, ToServer.Invite("Cia")), NotAllowed)
    isFailed(f.answers(alma, ToServer.Invite("")), BadMessage)
    f.answers(alma, ToServer.Invite("Cia")) match
      case Vector(ToClient.Invited("Cia", code)) => assertEquals(f.accept(code, TestClient())._2.snallians.size, 3)
      case other => fail(s"unexpected: $other")

  test("clientKey: a Snallian can add a client of their own, and an admin can do it for anyone"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma", None)
    val (bo, boIn) = f.newSnallian("Bo", Some(almaIn.snallian))
    isFailed(f.answers(bo, ToServer.InviteClient(almaIn.snallian)), NotAllowed)
    isFailed(f.answers(alma, ToServer.InviteClient(SnallianId("nobody"))), NotAllowed)
    for inviter <- Seq(bo, alma) do
      f.answers(inviter, ToServer.InviteClient(boIn.snallian)) match
        case Vector(ToClient.Invited("Bo", code)) =>
          val (_, in) = f.accept(code, TestClient())
          assertEquals(in.snallian, boIn.snallian)
          assertNotEquals(in.client, boIn.client)
        case other => fail(s"unexpected: $other")
    assertEquals(f.state.registry.snallians.size, 2)
    assertEquals(f.state.registry.clients.size, 4)

  test("clientKey: a client can sign in again, but not with the key of another client"):
    val f = Fixture()
    val almasPhone = TestClient()
    val (first, in) = f.accept(f.invite(InviteFor.NewSnallian("Alma", None)), almasPhone)
    f.disconnect(first)
    val c = f.connect()
    isFailed(f.answers(c, ToServer.SignIn(in.client, TestClient().sign(f.challenge(c)))), BadSignature)
    isFailed(f.answers(c, ToServer.SignIn(ClientId("none"), almasPhone.sign(f.challenge(c)))), UnknownClient)
    assertEquals(f.answers(c, ToServer.SignIn(in.client, almasPhone.sign(f.challenge(c)))), Vector(in))

  test("copiedLoginIsUseless: a challenge works once, and only in its own connection"):
    val f = Fixture()
    val phone = TestClient()
    val (first, in) = f.accept(f.invite(InviteFor.NewSnallian("Alma", None)), phone)
    f.disconnect(first)
    val c = f.connect()
    val signature = phone.sign(f.challenge(c))
    val other = f.connect()
    f.challenge(other)
    isFailed(f.answers(other, ToServer.SignIn(in.client, signature)), BadSignature)
    isFailed(f.answers(other, ToServer.SignIn(in.client, signature)), BadMessage)
    assertEquals(f.answers(c, ToServer.SignIn(in.client, signature)), Vector(in))

  test("clientKey: keys that are malformed or on another curve are refused"):
    val f = Fixture()
    val code = f.invite(InviteFor.NewSnallian("Alma", None))
    val other = TestClient("secp384r1")
    for (key, sign) <- Seq[(PublicKey, Challenge => Signature)](
      (other.key, other.sign),
      (PublicKey("not base64!"), _ => Signature("x")),
      (PublicKey(""), _ => Signature("")),
      (PublicKey("AAAA"), _ => Signature("AAAA")),
      (PublicKey(TestClient().key.value.take(40)), _ => Signature("AAAA")),
      (TestClient().key, _ => Signature("not base64!")),
      (TestClient().key, _ => Signature("AAAA")),
    ) do
      val c = f.connect()
      isFailed(f.answers(c, ToServer.AcceptInvite(code, key, sign(f.challenge(c)))), BadSignature)

  test("strangerIsRefused: nothing can be read or written without signing in"):
    val f = Fixture()
    val (_, almaIn) = f.newSnallian("Alma", None)
    val c = f.connect()
    for hasSaidHello <- Seq(false, true) do
      if hasSaidHello then f.challenge(c)
      isFailed(f.answers(c, snall(f.family, "x", "hi")), NotSignedIn, Some(SendId("x")))
      for m <- Seq(
        ToServer.ReadLatest(f.family, 10),
        ToServer.ReadAfter(f.family, EntryNr(0), 10),
        ToServer.ReadBefore(f.family, EntryNr(9), 10),
        ToServer.Invite("Eve"),
        ToServer.InviteClient(almaIn.snallian),
      ) do isFailed(f.answers(c, m), NotSignedIn)
    assertEquals(f.state.logs(f.family).entries.size, 0)

  test("strangerIsRefused: someone who is not signed in gets no snalls from others"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma", None)
    val stranger = f.connect()
    f.challenge(stranger)
    val receivers = f.send(alma, snall(f.family, "a1", "secret")).collect { case Send(to, _) => to }
    assertEquals(receivers, Vector(alma))

  test("familyChannel: a snall is saved, and then sent to everyone who is signed in, also the writer"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma", None)
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian))
    val effects = f.send(alma, snall(f.family, "a1", "Hej!"))
    val entry = f.state.logs(f.family).entries.head
    assertEquals(effects.head, SaveEntry(f.family, entry))
    assertEquals(effects.tail.toSet, Set(alma, bo).map(Send(_, ToClient.Entries(f.family, Seq(entry), EntryNr(1)))))

  test("sendAgainSafely: a snall that is sent twice is saved once"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma", None)
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian))
    f.send(alma, snall(f.family, "1", "Hej!"))
    val again = f.send(alma, snall(f.family, "1", "Hej!"))
    assertEquals(again, Vector(Send(alma, ToClient.Entries(f.family, f.state.logs(f.family).entries, EntryNr(1)))))
    f.send(bo, snall(f.family, "1", "Hej du!")) // the same sendId from another Snallian is another snall
    assertEquals(f.state.logs(f.family).entries.size, 2)

  test("familyChannel: snalls that break the rules are not saved, and the client is told which one"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma", None)
    isFailed(f.answers(alma, snall(f.family, "1", " ")), BadMessage, Some(SendId("1")))
    isFailed(f.answers(alma, snall(f.family, "", "hi")), BadMessage, Some(SendId("")))
    isFailed(f.answers(alma, snall(ChannelId("no"), "1", "hi")), UnknownChannel, Some(SendId("1")))
    isFailed(f.answers(alma, ToServer.ReadLatest(ChannelId("no"), 1)), UnknownChannel)
    assertEquals(f.state.logs(f.family).entries.size, 0)

  test("savedHistory: a Snallian who has been away can ask for what was missed"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma", None)
    for i <- 1 to 5 do f.send(alma, snall(f.family, s"$i", s"nr $i"))
    f.answers(alma, ToServer.ReadAfter(f.family, EntryNr(2), 2)) match
      case Vector(ToClient.Entries(_, entries, lastNr)) =>
        assertEquals(entries.map(_.nr.value), Seq(3L, 4L))
        assertEquals(lastNr, EntryNr(5))
      case other => fail(s"unexpected: $other")

  test("protocolVersion: another version is told so and disconnected"):
    val f = Fixture()
    val c = f.connect()
    assertEquals(
      f.send(c, ToServer.Hello(Protocol.Version + 1)),
      Vector(Send(c, ToClient.Failed(WrongVersion, None)), Close(c)),
    )

  test("what cannot be understood is answered, and a closed connection is ignored"):
    val f = Fixture()
    val c = f.connect()
    assertEquals(f.sendAny(c, None), Vector(Send(c, ToClient.Failed(BadMessage, None))))
    f.disconnect(c)
    assertEquals(f.send(c, ToServer.Hello(1)), Vector.empty)

  test("serverLeakGivesNoLogin: what is saved has no invitation codes, and is enough to restore the registry"):
    val f = Fixture()
    val (_, almaIn) = f.newSnallian("Alma", None)
    val code = f.invite(InviteFor.NewSnallian("Bo", Some(almaIn.snallian)))
    assert(!f.saved.toString.contains(code.value))
    assertEquals(f.restored, f.state.registry)
