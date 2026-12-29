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
      saved ++= effects.filter { case _: (SaveChange | SaveEntry | SaveBookmark) => true; case _ => false }
      effects

    val help: LeafId =
      val (s, effects) = core.createForEveryone(state, Tree.Help)
      state = s; keep(effects)
      state.registry.leaves.keys.head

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

    def accept(code: InviteCode, client: TestClient, name: String = "Alma"): (ConnectionId, ToClient.SignedIn) =
      val c = connect()
      answers(c, ToServer.AcceptInvite(code, client.key, client.sign(challenge(c)), Some(profile(name)))) match
        case Vector(signedIn: ToClient.SignedIn) => (c, signedIn)
        case other => fail(s"unexpected: $other")

    def newSnallian(name: String, invitedBy: Option[SnallianId] = None, leaf: Option[LeafId] = None): (ConnectionId, ToClient.SignedIn) =
      accept(invite(InviteFor.Person(name, invitedBy, leaf)), TestClient(), name)

    /** A channel in the branch of the Snallian. */
    def create(by: ConnectionId, path: String): LeafId =
      answers(by, ToServer.CreateLeaf(Path.read(path).get, LeafType.Channel)).collectFirst { case ToClient.LeafChanged(leaf) => leaf.id }
        .getOrElse(fail(s"$path was not created"))

    def inviteTo(leaf: LeafId, by: ConnectionId, name: String): InviteCode = answers(by, ToServer.Invite(leaf, name)) match
      case Vector(ToClient.Invited(_, code)) => code
      case other => fail(s"unexpected: $other")

    def giveTopBranch(branch: Path, owner: SnallianId): Unit =
      val (s, effects) = core.giveTopBranch(state, branch, owner)
      state = s; keep(effects)

    /** The registry that a restarted server would have. */
    def restored: Registry = saved.collect { case SaveChange(c) => c }.foldLeft(Registry())(_.updated(_))

  private def profile(name: String) = Profile(UserId.from(name).get, name)
  private def text(s: String) = Content.Plain(s)
  private def snall(channel: LeafId, sendId: String, s: String) = ToServer.Snall(channel, SendId(sendId), text(s))

  private def isFailed(answers: Vector[ToClient], reason: Reason, sendId: Option[SendId] = None)(using munit.Location) =
    assertEquals(answers, Vector(ToClient.Failed(reason, sendId)))

  test("inviteLink: an invited person becomes a Snallian with a channel of their own"):
    val f = Fixture()
    val (_, almaIn) = f.newSnallian("Alma")
    val (_, boIn) = f.newSnallian("Bo", Some(almaIn.snallian))
    assertEquals(boIn.snallians.map(_.name), Seq("Bo")) // they have not met yet
    assertEquals(boIn.leaves.map(_.path.text), Seq("/snallian/bo/me", "/snallo/help"))
    assertEquals(f.state.registry.inviters, Map(boIn.snallian -> almaIn.snallian))

  test("inviteToChannel: a new person joins both snallo and the channel, and the members are told"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    val (stranger, _) = f.newSnallian("Eve")
    val family = f.create(alma, "/snallian/alma/family")
    val code = f.inviteTo(family, alma, "Lillebror")
    val (c, bo) = (f.connect(), TestClient())
    assertEquals(
      { f.challenge(c); f.answers(c, ToServer.LookAtInvite(code)) },
      Vector(ToClient.InviteFound(code, InviteInfo.ForPerson(Some("Alma"), Path.read("/snallian/alma/family")))),
    )
    val effects = f.send(c, ToServer.AcceptInvite(code, bo.key, bo.sign(f.challenge(c)), Some(profile("Bo"))))
    assert(effects.head.isInstanceOf[SaveChange], "saved before anyone is told")
    val in = effects.collectFirst { case Send(`c`, in: ToClient.SignedIn) => in }.get
    assertEquals(in.leaves.map(_.path.text), Seq("/snallian/alma/family", "/snallian/bo/me", "/snallo/help"))
    assertEquals(in.snallians.map(_.name), Seq("Alma", "Bo"))
    assertEquals(in.leaves.head.members, Seq(almaIn.snallian, in.snallian))
    assertEquals(effects.collect { case Send(`alma`, ToClient.LeafChanged(leaf)) => leaf }, Vector(in.leaves.head))
    assertEquals(effects.collect { case Send(`alma`, ToClient.Introduced(who)) => who.map(_.name) }, Vector(Seq("Alma", "Bo")))
    assertEquals(effects.collect { case Send(`stranger`, m) => m }, Vector.empty)
    assertEquals(f.restored, f.state.registry)

  test("inviteToChannel: someone who already is a Snallian joins the channel with the link, and it works once"):
    val f = Fixture()
    val ((alma, _), (bo, boIn), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"), f.newSnallian("Eve"))
    val family = f.create(alma, "/snallian/alma/family")
    f.send(alma, snall(family, "1", "before"))
    val code = f.inviteTo(family, alma, "Bo")
    assertEquals(f.answers(bo, ToServer.LookAtInvite(code)).size, 1)
    val joined = f.answers(bo, ToServer.JoinLeaf(code))
    assertEquals(joined.collect { case ToClient.LeafChanged(leaf) => leaf.members.last }, Vector(boIn.snallian))
    assertEquals(joined.collect { case ToClient.Introduced(who) => who.map(_.name) }, Vector(Seq("Alma", "Bo")))
    f.answers(bo, ToServer.ReadLatest(family, 10)) match
      case Vector(ToClient.Entries(_, entries, _)) => assertEquals(entries.size, 1)
      case other => fail(s"unexpected: $other")
    isFailed(f.answers(eve, ToServer.JoinLeaf(code)), BadInvite)
    assertEquals(f.restored, f.state.registry)

  test("inviteToChannel: a link that is not for a channel cannot be used by someone who already is a Snallian"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    for inviteFor <- Seq(InviteFor.Person("Bo", None, None), InviteFor.NewClient(almaIn.snallian)) do
      val code = f.invite(inviteFor)
      isFailed(f.answers(alma, ToServer.JoinLeaf(code)), NotAllowed)
      assert(f.answers(alma, ToServer.LookAtInvite(code)).head.isInstanceOf[ToClient.InviteFound]) // it still works

  test("othersCannotSee: a leaf of others gets the same answer as one that does not exist, and nothing from it is sent"):
    val f = Fixture()
    val ((alma, almaIn), (eve, eveIn)) = (f.newSnallian("Alma"), f.newSnallian("Eve"))
    val family = f.create(alma, "/snallian/alma/family")
    val me = almaIn.leaves.find(l => Tree.isMe(l.path)).get.id
    for hidden <- Seq(family, me) do
      val receivers = f.send(alma, snall(hidden, "1", "secret")).collect { case Send(to, _) => to }
      assertEquals(receivers.toSet, Set(alma))
    for leaf <- Seq(family, me, LeafId("none")) do
      isFailed(f.answers(eve, snall(leaf, "1", "hi")), UnknownLeaf, Some(SendId("1")))
      isFailed(f.answers(eve, ToServer.Invite(leaf, "Eve")), UnknownLeaf)
      for m <- Seq(ToServer.ReadLatest(leaf, 10), ToServer.ReadAfter(leaf, EntryNr(0), 10), ToServer.ReadBefore(leaf, EntryNr(9), 10)) do
        isFailed(f.answers(eve, m), UnknownLeaf)
    assert(!eveIn.toString.contains("alma"))

  test("noteToSelf: nobody can be invited to me, and only an owner can invite"):
    val f = Fixture()
    val ((alma, almaIn), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    isFailed(f.answers(alma, ToServer.Invite(almaIn.leaves.head.id, "Bo")), NotAllowed)
    isFailed(f.answers(alma, ToServer.Invite(f.help, "Bo")), NotAllowed)
    val family = f.create(alma, "/snallian/alma/family")
    f.answers(bo, ToServer.JoinLeaf(f.inviteTo(family, alma, "Bo")))
    isFailed(f.answers(bo, ToServer.Invite(family, "Eve")), NotAllowed)
    isFailed(f.answers(alma, ToServer.Invite(family, "")), BadMessage)

  test("channelOwner: a leaf is created in one's own branch, once, and there is a limit"):
    val f = Fixture()
    val ((alma, _), (_, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    def create(path: String) = f.answers(alma, ToServer.CreateLeaf(Path.read(path).get, LeafType.Channel))
    for path <- Seq("/snallian/bo/family", "/snallo/party", "/open/alma", "/snallian/alma/a/b", "/other") do isFailed(create(path), NotAllowed)
    f.create(alma, "/snallian/alma/family")
    for path <- Seq("/snallian/alma/family", "/snallian/alma/me") do isFailed(create(path), PathTaken)
    for i <- 3 to Protocol.MaxNbrOfOwnLeaves do f.create(alma, s"/snallian/alma/c$i")
    isFailed(create("/snallian/alma/more"), NotAllowed)
    assertEquals(f.restored, f.state.registry)

  test("chooseUserId: a taken or reserved userid gets a suggestion, and cannot be used"):
    val f = Fixture()
    val (_, _) = f.newSnallian("Alma")
    val code = f.invite(InviteFor.Person("Alma", None, None))
    val (c, d) = (f.connect(), TestClient())
    f.challenge(c)
    for (wanted, suggested) <- Seq("alma" -> "alma2", "bo" -> "bo", "admin" -> "admin2", "a" -> "a2") do
      assertEquals(f.answers(c, ToServer.CheckUserId(code, UserId(wanted))), Vector(ToClient.UserIdChecked(UserId(wanted), UserId(suggested))))
    isFailed(f.answers(c, ToServer.CheckUserId(code, UserId("Å"))), BadUserId)
    isFailed(f.answers(c, ToServer.CheckUserId(InviteCode("guess"), UserId("alma"))), BadInvite) // strangers find out nothing
    for bad <- Seq(None, Some("alma"), Some("admin"), Some("Å"), Some("")) do
      val profile = bad.map(b => Profile(UserId(b), "Alma"))
      isFailed(f.answers(c, ToServer.AcceptInvite(code, d.key, d.sign(f.challenge(c)), profile)), BadUserId)
    isFailed(f.answers(c, ToServer.AcceptInvite(code, d.key, d.sign(f.challenge(c)), Some(Profile(UserId("alma2"), "")))), BadMessage)
    val (_, in) = f.accept(code, d, "Alma2") // the link still works
    assertEquals(in.leaves.head.path.text, "/snallian/alma2/me")

  test("askForHelp: everyone can read and write in help, and the writer is introduced once"):
    val f = Fixture()
    val ((alma, _), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    def heardByBo(sendId: String) = f.send(alma, snall(f.help, sendId, "Hjälp!")).collect { case Send(`bo`, m) => m }
    heardByBo("1") match
      case Vector(ToClient.Introduced(Seq(who)), _: ToClient.Entries) => assertEquals(who.name, "Alma")
      case other => fail(s"unexpected: $other")
    assertEquals(heardByBo("2").size, 1)
    assertEquals(f.newSnallian("Cia")._2.snallians.map(_.name), Seq("Alma", "Cia"))

  test("unreadElsewhere: how far a Snallian has read is told to all clients of that Snallian, and to nobody else"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val (tablet, _) = f.accept(f.invite(InviteFor.NewClient(almaIn.snallian)), TestClient())
    for i <- 1 to 3 do f.send(bo, snall(f.help, s"$i", "hi"))
    assertEquals(f.state.bookmark(boIn.snallian, f.help), EntryNr(3)) // one's own are not unread
    assertEquals(f.state.bookmark(almaIn.snallian, f.help), EntryNr(0))
    def told(message: ToServer) = f.send(alma, message).collect { case Send(to, m) => to -> m }.toSet
    val two = ToClient.MarkedRead(f.help, EntryNr(2))
    assertEquals(told(ToServer.MarkRead(f.help, EntryNr(2))), Set[(ConnectionId, ToClient)](alma -> two, tablet -> two))
    assertEquals(told(ToServer.MarkRead(f.help, EntryNr(1))), Set[(ConnectionId, ToClient)](alma -> two)) // never back
    f.send(alma, snall(f.help, "a", "hello"))
    assertEquals(f.state.bookmark(almaIn.snallian, f.help), EntryNr(2)) // the third is still unread
    f.send(alma, ToServer.MarkRead(f.help, EntryNr(99)))
    assertEquals(f.state.bookmark(almaIn.snallian, f.help), EntryNr(4)) // not further than there is
    isFailed(f.answers(alma, ToServer.MarkRead(boIn.leaves.find(l => Tree.isMe(l.path)).get.id, EntryNr(1))), UnknownLeaf)

  test("unreadElsewhere: someone who is new in a leaf starts with everything read"):
    val f = Fixture()
    val ((alma, _), (bo, boIn)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val family = f.create(alma, "/snallian/alma/family")
    for leaf <- Seq(family, f.help) do f.send(alma, snall(leaf, "1", "before"))
    f.answers(bo, ToServer.JoinLeaf(f.inviteTo(family, alma, "Bo")))
    assertEquals(f.state.bookmark(boIn.snallian, family), EntryNr(1))
    val (_, cia) = f.accept(f.inviteTo(family, alma, "Cia"), TestClient(), "Cia")
    assertEquals(cia.bookmarks.toSet, cia.leaves.map(l => Bookmark(l.id, EntryNr(if Tree.isMe(l.path) then 0 else 1))).toSet)

  test("inviteGroup: many can join with the same link until it is full, and only the owner sees how many"):
    val f = Fixture()
    val ((alma, _), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val family = f.create(alma, "/snallian/alma/family")
    def changes(effects: Vector[Effect]) = effects.collect { case Send(to, ToClient.GroupInviteChanged(`family`, g)) => to -> g.map(_.nbrOfJoined) }
    val (code, created) = f.send(alma, ToServer.InviteGroup(family, 2)) match
      case effects => (effects.collectFirst { case Send(`alma`, ToClient.Invited(_, code)) => code }.get, changes(effects))
    assertEquals(created, Vector(alma -> Some(0)))
    assertEquals(changes(f.send(bo, ToServer.JoinLeaf(code))), Vector(alma -> Some(1)))
    // A member who opens the link again does not take the place of someone else.
    assertEquals(f.answers(bo, ToServer.JoinLeaf(code)).collect { case ToClient.LeafChanged(l) => l.members.size }, Vector(2))
    val cia = TestClient()
    val (_, ciaIn) = f.accept(code, cia, "Cia")
    assert(ciaIn.leaves.exists(_.id == family))
    assertEquals(f.state.registry.inviters(ciaIn.snallian), f.state.registry.leaves(family).owner.get)
    assertEquals(f.accept(code, cia, "Cia")._2.snallian, ciaIn.snallian) // sent again, since the answer never came
    val eve = f.connect()
    f.challenge(eve)
    isFailed(f.answers(eve, ToServer.LookAtInvite(code)), BadInvite)
    assertEquals(f.state.registry.leaves(family).members.size, 3)
    assertEquals(f.restored, f.state.registry)

  test("inviteGroup: a link that is closed, replaced or too old cannot be used"):
    val f = Fixture()
    val ((alma, _), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val family = f.create(alma, "/snallian/alma/family")
    def newLink() = f.answers(alma, ToServer.InviteGroup(family, 40)).collectFirst { case ToClient.Invited(_, code) => code }.get
    val (first, second) = (newLink(), newLink())
    isFailed(f.answers(bo, ToServer.LookAtInvite(first)), BadInvite)
    assertEquals(f.answers(bo, ToServer.LookAtInvite(second)).size, 1)
    // The owner can see the link again, also after a restart.
    assertEquals(f.restored.groupInvite(family).map(_._2.inviteFor), Some(InviteFor.Group(f.state.registry.leaves(family).owner.get, family, 40, Some(second))))
    assertEquals(f.answers(alma, ToServer.CloseGroupInvite(family)), Vector(ToClient.GroupInviteChanged(family, None)))
    isFailed(f.answers(bo, ToServer.JoinLeaf(second)), BadInvite)
    val me = f.state.registry.leaves.values.find(l => l.path.text == "/snallian/alma/me").get.id
    for leaf <- Seq(me, f.help) do isFailed(f.answers(alma, ToServer.InviteGroup(leaf, 40)), NotAllowed)
    for max <- Seq(0, -1, Protocol.MaxNbrInGroup + 1) do isFailed(f.answers(alma, ToServer.InviteGroup(family, max)), BadMessage)
    for m <- Seq(ToServer.InviteGroup(family, 40), ToServer.CloseGroupInvite(family)) do isFailed(f.answers(bo, m), UnknownLeaf)
    assertEquals(f.restored, f.state.registry)

  test("topBranch: the one who has been given a branch can create channels there, and nobody else"):
    val f = Fixture()
    val ((alma, almaIn), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val path = Path("friends") / "all"
    for c <- Seq(alma, bo) do isFailed(f.answers(c, ToServer.CreateLeaf(path, LeafType.Channel)), NotAllowed)
    f.giveTopBranch(Path("friends"), almaIn.snallian)
    isFailed(f.answers(bo, ToServer.CreateLeaf(path, LeafType.Channel)), NotAllowed)
    val all = f.create(alma, path.text)
    assertEquals(f.state.registry.nbrOfLeavesIn(Path("friends")), 1)
    isFailed(f.answers(bo, ToServer.ReadLatest(all, 1)), UnknownLeaf)
    assertEquals(f.state.registry.branchesOf(f.state.registry.snallians(almaIn.snallian)).map(_.text), Seq("/snallian/alma", "/friends"))
    assertEquals(f.restored, f.state.registry)

  test("strangerIsRefused: someone with an invitation may take some time, but not others"):
    val f = Fixture()
    val code = f.invite(InviteFor.Person("Alma", None, None))
    val c = f.connect()
    isFailed(f.answers(c, ToServer.LookAtInvite(code)), BadMessage) // Hello comes first
    f.challenge(c)
    isFailed(f.answers(c, ToServer.LookAtInvite(InviteCode("guess"))), BadInvite)
    assert(!f.state.connections(c).mayStay)
    f.answers(c, ToServer.LookAtInvite(code))
    assert(f.state.connections(c).mayStay)
    isFailed(f.answers(c, ToServer.ReadLatest(f.help, 1)), NotSignedIn)

  test("linkWorksOnce: a used, wrong or empty code is refused"):
    val f = Fixture()
    val code = f.invite(InviteFor.Person("Alma", None, None))
    f.accept(code, TestClient())
    for bad <- Seq(code, InviteCode("guess"), InviteCode("")) do
      val (c, d) = (f.connect(), TestClient())
      isFailed(f.answers(c, ToServer.AcceptInvite(bad, d.key, d.sign(f.challenge(c)), Some(profile("Eve")))), BadInvite)
    assertEquals(f.state.registry.snallians.size, 1)

  test("inviteLink: a client that never got the answer can use its link again, but no other client can"):
    val f = Fixture()
    val phone = TestClient()
    val code = f.invite(InviteFor.Person("Alma", None, None))
    val (first, before) = f.accept(code, phone)
    f.disconnect(first)
    val savedBefore = f.saved
    val (_, after) = f.accept(code, phone)
    assertEquals(after, before)
    assertEquals(f.saved, savedBefore)
    assertEquals(f.restored, f.state.registry)
    val c = f.connect()
    // Someone else who knows both the code and the public key of the phone, but not the private key.
    isFailed(f.answers(c, ToServer.AcceptInvite(code, phone.key, TestClient().sign(f.challenge(c)), Some(profile("Eve")))), BadSignature)

  test("inviteLink: an invitation can be used for a week, but a client that has joined is not affected"):
    val f = Fixture()
    val (used, inTime, tooLate) = (f.invite(InviteFor.Person("Alma", None, None)), f.invite(InviteFor.Person("Bo", None, None)), f.invite(InviteFor.Person("Cai", None, None)))
    val phone = TestClient()
    f.accept(used, phone)
    f.wait(days = 6.99)
    f.accept(inTime, TestClient(), "Bo")
    f.wait(days = 0.02)
    val (c, d) = (f.connect(), TestClient())
    isFailed(f.answers(c, ToServer.AcceptInvite(tooLate, d.key, d.sign(f.challenge(c)), Some(profile("Eve")))), BadInvite)
    f.accept(used, phone)

  test("inviteLink: a failed signature does not use up the invitation"):
    val f = Fixture()
    val code = f.invite(InviteFor.Person("Alma", None, None))
    val (c, d) = (f.connect(), TestClient())
    f.challenge(c)
    isFailed(f.answers(c, ToServer.AcceptInvite(code, d.key, d.sign(Challenge("other")), Some(profile("Eve")))), BadSignature)
    f.accept(code, d)

  test("clientKey: a Snallian can add a client of their own, but not for anyone else"):
    val f = Fixture()
    val ((alma, _), (bo, boIn)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    for other <- Seq(boIn.snallian, SnallianId("nobody")) do isFailed(f.answers(alma, ToServer.InviteClient(other)), NotAllowed)
    f.answers(bo, ToServer.InviteClient(boIn.snallian)) match
      case Vector(ToClient.Invited("Bo", code)) =>
        val (_, in) = f.accept(code, TestClient())
        assertEquals(in.snallian, boIn.snallian)
        assertNotEquals(in.client, boIn.client)
      case other => fail(s"unexpected: $other")
    assertEquals(f.state.registry.snallians.size, 2)
    assertEquals(f.state.registry.clients.size, 3)

  test("clientKey: a client can sign in again, but not with the key of another client"):
    val f = Fixture()
    val almasPhone = TestClient()
    val (first, in) = f.accept(f.invite(InviteFor.Person("Alma", None, None)), almasPhone)
    f.disconnect(first)
    val c = f.connect()
    isFailed(f.answers(c, ToServer.SignIn(in.client, TestClient().sign(f.challenge(c)))), BadSignature)
    isFailed(f.answers(c, ToServer.SignIn(ClientId("none"), almasPhone.sign(f.challenge(c)))), UnknownClient)
    assertEquals(f.answers(c, ToServer.SignIn(in.client, almasPhone.sign(f.challenge(c)))), Vector(in))

  test("copiedLoginIsUseless: a challenge works once, and only in its own connection"):
    val f = Fixture()
    val phone = TestClient()
    val (first, in) = f.accept(f.invite(InviteFor.Person("Alma", None, None)), phone)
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
    val code = f.invite(InviteFor.Person("Alma", None, None))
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
      isFailed(f.answers(c, ToServer.AcceptInvite(code, key, sign(f.challenge(c)), Some(profile("Eve")))), BadSignature)

  test("strangerIsRefused: nothing can be read or written without signing in"):
    val f = Fixture()
    val (_, almaIn) = f.newSnallian("Alma")
    val c = f.connect()
    for hasSaidHello <- Seq(false, true) do
      if hasSaidHello then f.challenge(c)
      isFailed(f.answers(c, snall(f.help, "x", "hi")), NotSignedIn, Some(SendId("x")))
      for m <- Seq(
        ToServer.ReadLatest(f.help, 10),
        ToServer.ReadAfter(f.help, EntryNr(0), 10),
        ToServer.ReadBefore(f.help, EntryNr(9), 10),
        ToServer.Invite(f.help, "Eve"),
        ToServer.CreateLeaf(Tree.Snallians / "eve" / "x", LeafType.Channel),
        ToServer.JoinLeaf(InviteCode("guess")),
        ToServer.InviteClient(almaIn.snallian),
      ) do isFailed(f.answers(c, m), NotSignedIn)
    assertEquals(f.state.logs(f.help).entries.size, 0)

  test("strangerIsRefused: someone who is not signed in gets no snalls from others"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma")
    val stranger = f.connect()
    f.challenge(stranger)
    val receivers = f.send(alma, snall(f.help, "a1", "secret")).collect { case Send(to, _) => to }
    assertEquals(receivers.toSet, Set(alma))

  test("familyChannel: a snall is saved, and then sent to everyone who can see it, also the writer"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian))
    val effects = f.send(alma, snall(f.help, "a1", "Hej!"))
    val entry = f.state.logs(f.help).entries.head
    assertEquals(effects.head, SaveEntry(f.help, entry))
    assertEquals(effects.tail.filterNot { case Send(_, _: (ToClient.Introduced | ToClient.MarkedRead)) | _: SaveBookmark => true; case _ => false }.toSet, Set(alma, bo).map(Send(_, ToClient.Entries(f.help, Seq(entry), EntryNr(1)))))

  test("sendAgainSafely: a snall that is sent twice is saved once"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian))
    f.send(alma, snall(f.help, "1", "Hej!"))
    val again = f.send(alma, snall(f.help, "1", "Hej!"))
    assertEquals(again, Vector(Send(alma, ToClient.Entries(f.help, f.state.logs(f.help).entries, EntryNr(1)))))
    f.send(bo, snall(f.help, "1", "Hej du!")) // the same sendId from another Snallian is another snall
    assertEquals(f.state.logs(f.help).entries.size, 2)

  test("familyChannel: snalls that break the rules are not saved, and the client is told which one"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma")
    isFailed(f.answers(alma, snall(f.help, "1", " ")), BadMessage, Some(SendId("1")))
    isFailed(f.answers(alma, snall(f.help, "", "hi")), BadMessage, Some(SendId("")))
    isFailed(f.answers(alma, snall(LeafId("no"), "1", "hi")), UnknownLeaf, Some(SendId("1")))
    isFailed(f.answers(alma, ToServer.ReadLatest(LeafId("no"), 1)), UnknownLeaf)
    assertEquals(f.state.logs(f.help).entries.size, 0)

  test("savedHistory: a Snallian who has been away can ask for what was missed"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma")
    for i <- 1 to 5 do f.send(alma, snall(f.help, s"$i", s"nr $i"))
    f.answers(alma, ToServer.ReadAfter(f.help, EntryNr(2), 2)) match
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
    val (_, almaIn) = f.newSnallian("Alma")
    val code = f.invite(InviteFor.Person("Bo", Some(almaIn.snallian), None))
    assert(!f.saved.toString.contains(code.value))
    assertEquals(f.restored, f.state.registry)
