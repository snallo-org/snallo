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

    def accept(code: InviteCode, device: TestDevice): (ConnectionId, ToClient.SignedIn) =
      val c = connect()
      answers(c, ToServer.AcceptInvite(code, device.key, device.sign(challenge(c)))) match
        case Vector(signedIn: ToClient.SignedIn) => (c, signedIn)
        case other => fail(s"unexpected: $other")

    def newMember(name: String, invitedBy: Option[MemberId]): (ConnectionId, ToClient.SignedIn) =
      accept(invite(InviteFor.NewMember(name, invitedBy)), TestDevice())

    /** The registry that a restarted server would have. */
    def restored: Registry = saved.collect { case SaveChange(c) => c }.foldLeft(Registry())(_.updated(_))

  private def text(s: String) = Content.Plain(s)
  private def post(channel: ChannelId, sendId: String, s: String) = ToServer.Post(channel, SendId(sendId), text(s))

  private def isFailed(answers: Vector[ToClient], reason: Reason, sendId: Option[SendId] = None)(using munit.Location) =
    assertEquals(answers, Vector(ToClient.Failed(reason, sendId)))

  test("inviteLink: an invited person becomes a member, and the others are told"):
    val f = Fixture()
    val (alma, almaIn) = f.newMember("Alma", None)
    val (_, boIn) = f.newMember("Bo", Some(almaIn.member))
    assertEquals(boIn.members.map(_.name).toSet, Set("Alma", "Bo"))
    assertEquals(boIn.channels.map(_.name), Seq("family"))
    assertEquals(f.state.registry.members(boIn.member).invitedBy, Some(almaIn.member))

    val c = f.connect()
    val cia = TestDevice()
    val code = f.invite(InviteFor.NewMember("Cia", Some(almaIn.member)))
    val effects = f.send(c, ToServer.AcceptInvite(code, cia.key, cia.sign(f.challenge(c))))
    val told = effects.collect { case Send(to, ToClient.MemberJoined(m)) => to -> m.name }
    assert(told.contains(alma -> "Cia"))
    assert(!told.exists(_._1 == c))
    assert(effects.head.isInstanceOf[SaveChange], "saved before anyone is told")

  test("linkWorksOnce: a used, wrong or empty code is refused"):
    val f = Fixture()
    val code = f.invite(InviteFor.NewMember("Alma", None))
    f.accept(code, TestDevice())
    for bad <- Seq(code, InviteCode("guess"), InviteCode("")) do
      val (c, d) = (f.connect(), TestDevice())
      isFailed(f.answers(c, ToServer.AcceptInvite(bad, d.key, d.sign(f.challenge(c)))), BadInvite)
    assertEquals(f.state.registry.members.size, 1)

  test("inviteLink: a device that never got the answer can use its link again, but no other device can"):
    val f = Fixture()
    val phone = TestDevice()
    val code = f.invite(InviteFor.NewMember("Alma", None))
    val (first, before) = f.accept(code, phone)
    f.disconnect(first)
    val savedBefore = f.saved
    val (_, after) = f.accept(code, phone)
    assertEquals(after, before)
    assertEquals(f.saved, savedBefore)
    assertEquals(f.restored, f.state.registry)
    val c = f.connect()
    // Someone else who knows both the code and the public key of the phone, but not the private key.
    isFailed(f.answers(c, ToServer.AcceptInvite(code, phone.key, TestDevice().sign(f.challenge(c)))), BadSignature)

  test("inviteLink: an invitation can be used for a week, but a device that has joined is not affected"):
    val f = Fixture()
    val (used, inTime, tooLate) = (f.invite(InviteFor.NewMember("Alma", None)), f.invite(InviteFor.NewMember("Bo", None)), f.invite(InviteFor.NewMember("Cai", None)))
    val phone = TestDevice()
    f.accept(used, phone)
    f.wait(days = 6.99)
    f.accept(inTime, TestDevice())
    f.wait(days = 0.02)
    val (c, d) = (f.connect(), TestDevice())
    isFailed(f.answers(c, ToServer.AcceptInvite(tooLate, d.key, d.sign(f.challenge(c)))), BadInvite)
    f.accept(used, phone)

  test("inviteLink: a failed signature does not use up the invitation"):
    val f = Fixture()
    val code = f.invite(InviteFor.NewMember("Alma", None))
    val (c, d) = (f.connect(), TestDevice())
    f.challenge(c)
    isFailed(f.answers(c, ToServer.AcceptInvite(code, d.key, d.sign(Challenge("other")))), BadSignature)
    f.accept(code, d)

  test("inviteLink: only an admin can invite new members, and the name has to be valid"):
    val f = Fixture()
    val (alma, almaIn) = f.newMember("Alma", None)
    val (bo, _) = f.newMember("Bo", Some(almaIn.member))
    isFailed(f.answers(bo, ToServer.Invite("Cia")), NotAllowed)
    isFailed(f.answers(alma, ToServer.Invite("")), BadMessage)
    f.answers(alma, ToServer.Invite("Cia")) match
      case Vector(ToClient.Invited("Cia", code)) => assertEquals(f.accept(code, TestDevice())._2.members.size, 3)
      case other => fail(s"unexpected: $other")

  test("deviceKey: a member can add a device of their own, and an admin can do it for anyone"):
    val f = Fixture()
    val (alma, almaIn) = f.newMember("Alma", None)
    val (bo, boIn) = f.newMember("Bo", Some(almaIn.member))
    isFailed(f.answers(bo, ToServer.InviteDevice(almaIn.member)), NotAllowed)
    isFailed(f.answers(alma, ToServer.InviteDevice(MemberId("nobody"))), NotAllowed)
    for inviter <- Seq(bo, alma) do
      f.answers(inviter, ToServer.InviteDevice(boIn.member)) match
        case Vector(ToClient.Invited("Bo", code)) =>
          val (_, in) = f.accept(code, TestDevice())
          assertEquals(in.member, boIn.member)
          assertNotEquals(in.device, boIn.device)
        case other => fail(s"unexpected: $other")
    assertEquals(f.state.registry.members.size, 2)
    assertEquals(f.state.registry.devices.size, 4)

  test("deviceKey: a device can sign in again, but not with the key of another device"):
    val f = Fixture()
    val almasPhone = TestDevice()
    val (first, in) = f.accept(f.invite(InviteFor.NewMember("Alma", None)), almasPhone)
    f.disconnect(first)
    val c = f.connect()
    isFailed(f.answers(c, ToServer.SignIn(in.device, TestDevice().sign(f.challenge(c)))), BadSignature)
    isFailed(f.answers(c, ToServer.SignIn(DeviceId("none"), almasPhone.sign(f.challenge(c)))), UnknownDevice)
    assertEquals(f.answers(c, ToServer.SignIn(in.device, almasPhone.sign(f.challenge(c)))), Vector(in))

  test("copiedLoginIsUseless: a challenge works once, and only in its own connection"):
    val f = Fixture()
    val phone = TestDevice()
    val (first, in) = f.accept(f.invite(InviteFor.NewMember("Alma", None)), phone)
    f.disconnect(first)
    val c = f.connect()
    val signature = phone.sign(f.challenge(c))
    val other = f.connect()
    f.challenge(other)
    isFailed(f.answers(other, ToServer.SignIn(in.device, signature)), BadSignature)
    isFailed(f.answers(other, ToServer.SignIn(in.device, signature)), BadMessage)
    assertEquals(f.answers(c, ToServer.SignIn(in.device, signature)), Vector(in))

  test("deviceKey: keys that are malformed or on another curve are refused"):
    val f = Fixture()
    val code = f.invite(InviteFor.NewMember("Alma", None))
    val other = TestDevice("secp384r1")
    for (key, sign) <- Seq[(PublicKey, Challenge => Signature)](
      (other.key, other.sign),
      (PublicKey("not base64!"), _ => Signature("x")),
      (PublicKey(""), _ => Signature("")),
      (PublicKey("AAAA"), _ => Signature("AAAA")),
      (PublicKey(TestDevice().key.value.take(40)), _ => Signature("AAAA")),
      (TestDevice().key, _ => Signature("not base64!")),
      (TestDevice().key, _ => Signature("AAAA")),
    ) do
      val c = f.connect()
      isFailed(f.answers(c, ToServer.AcceptInvite(code, key, sign(f.challenge(c)))), BadSignature)

  test("strangerIsRefused: nothing can be read or written without signing in"):
    val f = Fixture()
    val (_, almaIn) = f.newMember("Alma", None)
    val c = f.connect()
    for hasSaidHello <- Seq(false, true) do
      if hasSaidHello then f.challenge(c)
      isFailed(f.answers(c, post(f.family, "x", "hi")), NotSignedIn, Some(SendId("x")))
      for m <- Seq(
        ToServer.ReadLatest(f.family, 10),
        ToServer.ReadAfter(f.family, EntryNr(0), 10),
        ToServer.ReadBefore(f.family, EntryNr(9), 10),
        ToServer.Invite("Eve"),
        ToServer.InviteDevice(almaIn.member),
      ) do isFailed(f.answers(c, m), NotSignedIn)
    assertEquals(f.state.logs(f.family).entries.size, 0)

  test("strangerIsRefused: someone who is not signed in gets no messages from others"):
    val f = Fixture()
    val (alma, _) = f.newMember("Alma", None)
    val stranger = f.connect()
    f.challenge(stranger)
    val receivers = f.send(alma, post(f.family, "a1", "secret")).collect { case Send(to, _) => to }
    assertEquals(receivers, Vector(alma))

  test("familyChannel: a message is saved, and then sent to everyone who is signed in, also the writer"):
    val f = Fixture()
    val (alma, almaIn) = f.newMember("Alma", None)
    val (bo, _) = f.newMember("Bo", Some(almaIn.member))
    val effects = f.send(alma, post(f.family, "a1", "Hej!"))
    val entry = f.state.logs(f.family).entries.head
    assertEquals(effects.head, SaveEntry(f.family, entry))
    assertEquals(effects.tail.toSet, Set(alma, bo).map(Send(_, ToClient.Entries(f.family, Seq(entry), EntryNr(1)))))

  test("sendAgainSafely: a message that is sent twice is posted once"):
    val f = Fixture()
    val (alma, almaIn) = f.newMember("Alma", None)
    val (bo, _) = f.newMember("Bo", Some(almaIn.member))
    f.send(alma, post(f.family, "1", "Hej!"))
    val again = f.send(alma, post(f.family, "1", "Hej!"))
    assertEquals(again, Vector(Send(alma, ToClient.Entries(f.family, f.state.logs(f.family).entries, EntryNr(1)))))
    f.send(bo, post(f.family, "1", "Hej du!")) // the same sendId from another member is another message
    assertEquals(f.state.logs(f.family).entries.size, 2)

  test("familyChannel: messages that break the rules are not posted, and the client is told which one"):
    val f = Fixture()
    val (alma, _) = f.newMember("Alma", None)
    isFailed(f.answers(alma, post(f.family, "1", " ")), BadMessage, Some(SendId("1")))
    isFailed(f.answers(alma, post(f.family, "", "hi")), BadMessage, Some(SendId("")))
    isFailed(f.answers(alma, post(ChannelId("no"), "1", "hi")), UnknownChannel, Some(SendId("1")))
    isFailed(f.answers(alma, ToServer.ReadLatest(ChannelId("no"), 1)), UnknownChannel)
    assertEquals(f.state.logs(f.family).entries.size, 0)

  test("savedHistory: a member who has been away can ask for what was missed"):
    val f = Fixture()
    val (alma, _) = f.newMember("Alma", None)
    for i <- 1 to 5 do f.send(alma, post(f.family, s"$i", s"nr $i"))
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
    val (_, almaIn) = f.newMember("Alma", None)
    val code = f.invite(InviteFor.NewMember("Bo", Some(almaIn.member)))
    assert(!f.saved.toString.contains(code.value))
    assertEquals(f.restored, f.state.registry)
