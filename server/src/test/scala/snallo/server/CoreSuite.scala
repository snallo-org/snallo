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
      def newDigits(nbrOfDigits: Int) = next().toString.takeRight(nbrOfDigits).reverse.padTo(nbrOfDigits, '0').reverse
    , canMail = true)
    var state = State()
    var mails = Vector.empty[Mail]
    var saved = Vector.empty[Effect]

    private def keep(effects: Vector[Effect]): Vector[Effect] =
      saved ++= effects.filter { case _: (SaveChange | SaveEntry | SaveBookmark) => true; case _ => false }
      mails ++= effects.collect { case SendMail(mail) => mail }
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
      case Vector(ToClient.Welcome(_, challenge, _, _, _)) => challenge
      case other => fail(s"unexpected: $other")

    def accept(code: InviteCode, client: TestClient, name: String = "Alma"): (ConnectionId, ToClient.SignedIn) =
      val c = connect()
      answers(c, ToServer.AcceptInvite(code, client.key, client.sign(challenge(c)), Some(profile(name)))) match
        case (signedIn: ToClient.SignedIn) +: _ => (c, signedIn)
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

    /** What a stranger does who has lost all clients. Returns the links in the mail, if there was one. */
    def askForMailLink(address: String): Seq[(UserId, InviteCode)] =
      val c = connect()
      challenge(c)
      val effects = send(c, ToServer.AskForMailLink(address, "sv"))
      assertEquals(effects, Vector(Send(c, ToClient.MailLinkAsked(address)), MakeMailLinks(address, "sv"))) // the same for all addresses
      val (s, later) = core.mailLinks(state, address, "sv")
      state = s; keep(later)
      later.collect { case SendMail(Mail.Links(_, _, links)) => links }.flatten

    def setMail(by: ConnectionId, address: String): Unit =
      assertEquals(answers(by, ToServer.SetMail(address, "sv")), Vector(ToClient.MailCodeSent(address.toLowerCase)))
      assertEquals(answers(by, ToServer.ConfirmMail(lastCode)), Vector(ToClient.MailChanged(Some(address.toLowerCase))))

    def lastCode: String = mails.collect { case Mail.Code(_, _, _, code) => code }.last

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
    for path <- Seq("/snallian/bo/family", "/snallo/party", "/open/alma", "/snallian/alma/a/b", "/snallian/alma/dm", "/other") do isFailed(create(path), NotAllowed)
    f.create(alma, "/snallian/alma/family")
    for path <- Seq("/snallian/alma/family", "/snallian/alma/me") do isFailed(create(path), PathTaken)
    for i <- 3 to Protocol.MaxNbrOfOwnLeaves do f.create(alma, s"/snallian/alma/c$i")
    isFailed(create("/snallian/alma/more"), NotAllowed)
    assertEquals(f.restored, f.state.registry)

  test("renameChannel: everything follows with, the members are told, and the old path stays taken"):
    val f = Fixture()
    val ((alma, almaIn), (bo, _), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"), f.newSnallian("Eve"))
    val family = f.create(alma, "/snallian/alma/family")
    val code = f.inviteTo(family, alma, "Eve")
    f.answers(bo, ToServer.JoinLeaf(f.inviteTo(family, alma, "Bo")))
    f.send(bo, snall(family, "1", "hi"))
    f.send(alma, ToServer.MarkRead(family, EntryNr(1)))
    val (old, renamed) = (Tree.home(UserId("alma")) / "family", Tree.home(UserId("alma")) / "new-family")
    val effects = f.send(alma, ToServer.RenameLeaf(family, "new-family"))
    for c <- Seq(alma, bo) do
      val heard = effects.collect { case Send(`c`, m) => m }
      assertEquals(heard.collect { case ToClient.LeafChanged(l) => (l.id, l.path, l.earlierPaths, l.members.size) }, Vector((family, renamed, Seq(old), 2)))
      assertEquals(heard.collect { case ToClient.Entries(_, Seq(Entry(nr, Event.Moved(by, _, from, to))), last) => (nr, by, from, to, last) },
        Vector((EntryNr(2), almaIn.snallian, old, renamed, EntryNr(2))))
    assert(!effects.exists { case Send(`eve`, _) => true; case _ => false })
    assertEquals(f.state.bookmark(almaIn.snallian, family), EntryNr(2)) // she knows about it herself
    assertEquals(f.answers(eve, ToServer.LookAtInvite(code)), Vector(ToClient.InviteFound(code, InviteInfo.ForPerson(Some("Alma"), Some(renamed)))))
    f.answers(eve, ToServer.JoinLeaf(code))
    assertEquals(f.state.registry.leaves(family).members.size, 3)
    assertEquals(f.state.logs(family).entries.size, 2)
    // The old name cannot lead to something else, but the channel can get it back.
    isFailed(f.answers(alma, ToServer.CreateLeaf(old, LeafType.Channel)), PathTaken)
    val other = f.create(alma, "/snallian/alma/other")
    for name <- Seq("family", "new-family", "me") do isFailed(f.answers(alma, ToServer.RenameLeaf(other, name)), PathTaken)
    f.send(alma, ToServer.RenameLeaf(family, "family"))
    assertEquals(f.state.registry.leaves(family).earlierPaths, Seq(renamed))
    assertEquals(f.send(alma, ToServer.RenameLeaf(family, "family")).size, 1) // already so
    assertEquals(f.restored, f.state.registry)

  test("renameChannel: only the owner can, only to a good name, and not again and again"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"), f.newSnallian("Eve"))
    val family = f.create(alma, "/snallian/alma/family")
    f.answers(bo, ToServer.JoinLeaf(f.inviteTo(family, alma, "Bo")))
    isFailed(f.answers(bo, ToServer.RenameLeaf(family, "mine")), NotAllowed)
    isFailed(f.answers(eve, ToServer.RenameLeaf(family, "mine")), UnknownLeaf)
    for bad <- Seq("", "Å", "a/b", "-a", "dm", "x" * 31) do isFailed(f.answers(alma, ToServer.RenameLeaf(family, bad)), NotAllowed)
    for leaf <- Seq(almaIn.leaves.head.id, f.help) do isFailed(f.answers(alma, ToServer.RenameLeaf(leaf, "mine")), NotAllowed)
    def rename(name: String) =
      f.answers(alma, ToServer.RenameLeaf(family, name))
      assertEquals(f.state.registry.leaves(family).path.name, name)
    for i <- 1 to Protocol.MaxNbrOfEarlierPaths do rename(s"n$i")
    isFailed(f.answers(alma, ToServer.RenameLeaf(family, "more")), NotAllowed)
    rename("family") // back to one of them
    // Someone who has lost the branch still owns the channel, but does not decide about names in the branch.
    f.giveTopBranch(Path("friends"), almaIn.snallian)
    val all = f.create(alma, "/friends/all")
    f.giveTopBranch(Path("friends"), boIn.snallian)
    isFailed(f.answers(alma, ToServer.RenameLeaf(all, "mine")), NotAllowed)
    assertEquals(f.restored, f.state.registry)

  private def to(c: ConnectionId, effects: Vector[Effect]) = effects.collect { case Send(`c`, m) => m }

  test("directMessage: one asks and the other says yes, and they share a channel with one path each"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"), f.newSnallian("Eve"))
    val (almasId, bosId) = (almaIn.snallian, boIn.snallian)
    val asked = f.send(alma, ToServer.AskDirect(bosId))
    assertEquals(to(alma, asked), Vector(ToClient.DirectQuestions(Seq.empty, Seq(bosId))))
    assertEquals(to(bo, asked), Vector(ToClient.Introduced(Seq(Snallian(almasId, UserId("alma"), "Alma"))), ToClient.DirectQuestions(Seq(almasId), Seq.empty)))
    assertEquals(f.state.registry.leavesSeenBy(bosId), f.state.registry.leavesSeenBy(bosId).filterNot(_.isDirect)) // nothing to write in yet
    val answered = f.send(bo, ToServer.AnswerDirect(almasId, isYes = true))
    def pathTo(c: ConnectionId) = to(c, answered).collect { case ToClient.LeafChanged(l) => l.path.text }
    assertEquals((pathTo(alma), pathTo(bo)), (Vector("/snallian/alma/dm/bo"), Vector("/snallian/bo/dm/alma")))
    for c <- Seq(alma, bo) do assert(to(c, answered).contains(ToClient.DirectQuestions(Seq.empty, Seq.empty)))
    val leaf = f.state.registry.directLeaf(almasId, bosId).get
    assertEquals(f.state.registry.directLeaf(bosId, almasId), Some(leaf))
    assertEquals((f.state.bookmark(almasId, leaf.id), f.state.bookmark(bosId, leaf.id)), (EntryNr(0), EntryNr(1))) // she sees that there is an answer
    for (c, i) <- Seq(alma, bo).zipWithIndex do
      val told = f.send(c, snall(leaf.id, s"$i", "hi"))
      for other <- Seq(alma, bo) do assert(to(other, told).exists { case _: ToClient.Entries => true; case _ => false })
      assertEquals(to(eve, told), Vector.empty)
    for (id, path) <- Seq(almasId -> "/snallian/alma/dm/bo", bosId -> "/snallian/bo/dm/alma") do
      assertEquals(f.state.registry.leavesSeenBy(id).filter(_.isDirect).map(_.path.text), Seq(path))
    assertEquals(to(eve, asked ++ answered), Vector.empty)
    assertEquals(f.restored, f.state.registry)

  test("directMessage: nobody else can see the channel, write in it, be invited to it or change it"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn), (eve, eveIn)) = (f.newSnallian("Alma"), f.newSnallian("Bo"), f.newSnallian("Eve"))
    f.send(alma, ToServer.AskDirect(boIn.snallian))
    f.send(bo, ToServer.AnswerDirect(almaIn.snallian, isYes = true))
    val leaf = f.state.registry.directLeaf(almaIn.snallian, boIn.snallian).get.id
    isFailed(f.answers(eve, snall(leaf, "1", "hi")), UnknownLeaf, Some(SendId("1")))
    for m <- Seq(ToServer.ReadLatest(leaf, 10), ToServer.ReadAfter(leaf, EntryNr(0), 10), ToServer.ReadBefore(leaf, EntryNr(9), 10),
      ToServer.MarkRead(leaf, EntryNr(1)), ToServer.Invite(leaf, "Eve"), ToServer.InviteGroup(leaf, 2), ToServer.RenameLeaf(leaf, "x"))
    do isFailed(f.answers(eve, m), UnknownLeaf)
    for c <- Seq(alma, bo); m <- Seq(ToServer.Invite(leaf, "Eve"), ToServer.InviteGroup(leaf, 2), ToServer.CloseGroupInvite(leaf), ToServer.RenameLeaf(leaf, "x"))
    do isFailed(f.answers(c, m), NotAllowed)
    // Not even someone who has the userid of one of them as the name of a channel, or who runs snallo.
    for path <- Seq("/snallian/eve/dm", "/snallian/eve/dm/alma", "/snallian/alma/dm/bo", "/snallian/alma/dm/eve") do
      isFailed(f.answers(eve, ToServer.CreateLeaf(Path.read(path).get, LeafType.Channel)), NotAllowed)
    assertEquals(f.state.registry.leavesSeenBy(eveIn.snallian).filter(_.isDirect), Seq.empty)
    assertEquals(f.state.registry.leaves(leaf).members, Seq(almaIn.snallian, boIn.snallian))

  test("directMessage: the one who gets a no cannot see it, and cannot ask again, but the other can"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val (almasId, bosId) = (almaIn.snallian, boIn.snallian)
    val waiting = Vector(ToClient.DirectQuestions(Seq.empty, Seq(bosId)))
    assertEquals(f.answers(alma, ToServer.AskDirect(bosId)), waiting)
    assertEquals(f.answers(alma, ToServer.AskDirect(bosId)), waiting)
    val declined = f.send(bo, ToServer.AnswerDirect(almasId, isYes = false))
    assertEquals(to(alma, declined), Vector.empty)
    assertEquals(to(bo, declined), Vector(ToClient.DirectQuestions(Seq.empty, Seq.empty)))
    val again = f.send(alma, ToServer.AskDirect(bosId))
    assertEquals((to(alma, again), to(bo, again)), (waiting, Vector.empty)) // just as before the answer
    assertEquals(f.restored, f.state.registry)
    // It is too late to say yes, but Bo can ask. Then it is a yes at once, just as if he had not answered before.
    assertEquals(f.answers(bo, ToServer.AnswerDirect(almasId, isYes = true)), Vector(ToClient.DirectQuestions(Seq.empty, Seq.empty)))
    assertEquals(f.state.registry.directLeaf(almasId, bosId), None)
    val changed = f.send(bo, ToServer.AskDirect(almasId))
    assertEquals(to(alma, changed).last, ToClient.DirectQuestions(Seq.empty, Seq.empty))
    assert(f.state.registry.directLeaf(almasId, bosId).isDefined)
    assertEquals(f.restored, f.state.registry)

  test("directMessage: a question is still there after signing in again, and two who ask each other both mean yes"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    val (bosKey, code) = (TestClient(), f.invite(InviteFor.Person("Bo", None, None)))
    val (bo, boIn) = f.accept(code, bosKey, "Bo")
    f.disconnect(bo)
    f.send(alma, ToServer.AskDirect(boIn.snallian))
    val back = f.connect()
    val heard = f.answers(back, ToServer.SignIn(boIn.client, bosKey.sign(f.challenge(back))))
    assert(heard.contains(ToClient.DirectQuestions(Seq(almaIn.snallian), Seq.empty)))
    assertEquals(heard.collect { case in: ToClient.SignedIn => in.snallians.map(_.name) }, Vector(Seq("Alma", "Bo"))) // he has not met her before
    val asked = f.send(back, ToServer.AskDirect(almaIn.snallian))
    val leaves = f.state.registry.leaves.values.filter(_.isDirect)
    assertEquals(leaves.size, 1)
    for c <- Seq(alma, back) do assert(to(c, asked).exists { case ToClient.LeafChanged(l) => l.isDirect; case _ => false })
    // Asking someone one already has a channel with leads there.
    assertEquals(f.answers(back, ToServer.AskDirect(almaIn.snallian)).collect { case ToClient.LeafChanged(l) => l.path.text }, Vector("/snallian/bo/dm/alma"))
    assertEquals(f.state.registry.leaves.values.count(_.isDirect), 1)

  test("directMessage: there is a limit for questions without a yes, and nobody can ask themselves or a stranger"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    for id <- Seq(almaIn.snallian, SnallianId("nobody")) do isFailed(f.answers(alma, ToServer.AskDirect(id)), NotAllowed)
    val others = (0 to Protocol.MaxNbrOfDirectQuestions).map(i => f.newSnallian(s"Bo$i"))
    for ((c, in), i) <- others.init.zipWithIndex do
      assertEquals(f.answers(alma, ToServer.AskDirect(in.snallian)).size, 1)
      if i % 2 == 0 then f.send(c, ToServer.AnswerDirect(almaIn.snallian, isYes = false)) // the limit does not tell who has said no
    isFailed(f.answers(alma, ToServer.AskDirect(others.last._2.snallian)), TooManyQuestions)
    f.send(others(1)._1, ToServer.AnswerDirect(almaIn.snallian, isYes = true))
    assertEquals(f.answers(alma, ToServer.AskDirect(others.last._2.snallian)).size, 1)
    assertEquals(f.restored, f.state.registry)

  test("directMessage: either can close the channel, both can still read, and only the one who closed it can open it"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"), f.newSnallian("Eve"))
    val (almasId, bosId) = (almaIn.snallian, boIn.snallian)
    f.send(alma, ToServer.AskDirect(bosId))
    f.send(bo, ToServer.AnswerDirect(almasId, isYes = true))
    val leaf = f.state.registry.directLeaf(almasId, bosId).get.id
    f.send(alma, snall(leaf, "1", "hi"))
    val closed = f.send(bo, ToServer.CloseDirect(leaf))
    for (c, path) <- Seq(alma -> "/snallian/alma/dm/bo", bo -> "/snallian/bo/dm/alma") do
      assertEquals(to(c, closed).collect { case ToClient.LeafChanged(l) => (l.path.text, l.closedBy) }, Vector((path, Seq(bosId))))
    assertEquals(to(eve, closed), Vector.empty)
    val size = f.state.logs(leaf).entries.size
    for c <- Seq(alma, bo) do isFailed(f.answers(c, snall(leaf, "2", "hi")), NotAllowed, Some(SendId("2")))
    assert(f.answers(alma, snall(leaf, "1", "hi")).exists { case _: ToClient.Entries => true; case _ => false }) // sent again, but saved before
    assertEquals(f.state.logs(leaf).entries.size, size)
    for c <- Seq(alma, bo) do assert(f.answers(c, ToServer.ReadLatest(leaf, 10)).exists { case ToClient.Entries(_, es, _) => es.size == size; case _ => false })
    f.send(alma, ToServer.OpenDirect(leaf)) // she has not closed it
    f.send(alma, ToServer.AskDirect(bosId))
    assertEquals(f.state.registry.leaves(leaf).closedBy, Seq(bosId))
    f.send(alma, ToServer.CloseDirect(leaf))
    f.send(alma, ToServer.CloseDirect(leaf))
    f.send(bo, ToServer.OpenDirect(leaf))
    assertEquals(f.state.registry.leaves(leaf).closedBy, Seq(almasId))
    assertEquals(f.restored, f.state.registry)
    f.send(alma, ToServer.OpenDirect(leaf))
    f.send(bo, snall(leaf, "3", "hi again"))
    assertEquals(f.state.logs(leaf).entries.size, size + 1)
    for m <- Seq(ToServer.CloseDirect(leaf), ToServer.OpenDirect(leaf)) do isFailed(f.answers(eve, m), UnknownLeaf)
    val family = f.create(alma, "/snallian/alma/family")
    for id <- Seq(family, f.help, almaIn.leaves.head.id) do isFailed(f.answers(alma, ToServer.CloseDirect(id)), NotAllowed)
    assertEquals(f.restored, f.state.registry)

  test("editSnall, deleteSnall: everyone sees the change, and nobody can be sent what the snall said before"):
    val f = Fixture()
    val ((alma, almaIn), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Eve"))
    val family = f.create(alma, "/snallian/alma/family")
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian), Some(family))
    f.send(alma, snall(family, "1", "helo"))
    f.send(alma, snall(family, "2", "oops"))
    val (first, second) = (EntryNr(1), EntryNr(2))
    val edited = f.send(alma, ToServer.EditSnall(family, first, text("hello")))
    val deleted = f.send(alma, ToServer.DeleteSnall(family, second))
    for c <- Seq(alma, bo) do
      assert(to(c, edited).exists { case ToClient.Entries(_, Seq(Entry(nr, Event.Edited(_, _, `first`, _))), last) => nr == last; case _ => false })
      assert(to(c, deleted).exists { case ToClient.Entries(_, Seq(Entry(_, Event.Deleted(_, _, `second`))), _) => true; case _ => false })
    assertEquals(to(eve, edited ++ deleted), Vector.empty)
    for question <- Seq(ToServer.ReadLatest(family, 10), ToServer.ReadAfter(family, EntryNr(0), 10), ToServer.ReadBefore(family, EntryNr(9), 10)) do
      val answer = f.answers(bo, question).toString
      assert(answer.contains("hello") && !answer.contains("helo)") && !answer.contains("oops"), answer)
    // Sent again by a client that did not get an answer the first time.
    assert(!f.answers(alma, snall(family, "2", "oops")).toString.contains("oops"))
    assertEquals(f.state.logs(family).entries.size, 4)

  test("editSnall, deleteSnall: only one's own snalls, and only what can be changed"):
    val f = Fixture()
    val ((alma, almaIn), (eve, _)) = (f.newSnallian("Alma"), f.newSnallian("Eve"))
    val family = f.create(alma, "/snallian/alma/family")
    val (bo, _) = f.newSnallian("Bo", Some(almaIn.snallian), Some(family))
    f.send(alma, snall(family, "1", "hi"))
    val nr = EntryNr(1)
    def changes(nr: EntryNr) = Seq(ToServer.EditSnall(family, nr, text("ha")), ToServer.DeleteSnall(family, nr))
    for m <- changes(nr) do
      isFailed(f.answers(bo, m), NotAllowed)
      isFailed(f.answers(eve, m), UnknownLeaf)
    for nr <- Seq(0L, -1L, 2L, Long.MaxValue, (1L << 32) + 1); m <- changes(EntryNr(nr)) do isFailed(f.answers(alma, m), NotAllowed)
    for content <- Seq(text(" "), text("x" * (Protocol.MaxTextLength + 1)), Content.Deleted(Millis(1))) do
      isFailed(f.answers(alma, ToServer.EditSnall(family, nr, content)), BadMessage)
    isFailed(f.answers(alma, ToServer.Snall(family, SendId("2"), Content.Deleted(Millis(1)))), BadMessage, Some(SendId("2")))
    assertEquals(to(bo, f.send(alma, ToServer.EditSnall(family, nr, text("hi")))), Vector.empty) // it already says that
    assertEquals(f.state.logs(family).entries.size, 1)
    f.send(alma, ToServer.DeleteSnall(family, nr))
    assertEquals(to(bo, f.send(alma, ToServer.DeleteSnall(family, nr))), Vector.empty)
    isFailed(f.answers(alma, ToServer.EditSnall(family, nr, text("back"))), NotAllowed)
    isFailed(f.answers(alma, ToServer.DeleteSnall(family, EntryNr(2))), NotAllowed) // that is where it was deleted
    assertEquals(f.state.logs(family).entries.size, 2)

  test("deleteSnall: in a closed direct channel snalls can be deleted, but not edited"):
    val f = Fixture()
    val ((alma, almaIn), (bo, boIn)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    f.send(alma, ToServer.AskDirect(boIn.snallian))
    f.send(bo, ToServer.AnswerDirect(almaIn.snallian, isYes = true))
    val leaf = f.state.registry.directLeaf(almaIn.snallian, boIn.snallian).get.id
    f.send(alma, snall(leaf, "1", "hi"))
    val nr = f.state.logs(leaf).lastNr
    f.send(bo, ToServer.CloseDirect(leaf))
    isFailed(f.answers(alma, ToServer.EditSnall(leaf, nr, text("ha"))), NotAllowed)
    f.send(alma, ToServer.DeleteSnall(leaf, nr))
    assertEquals(f.state.logs(leaf).snall(nr).flatMap(_.content.textIfAny), None)

  test("chooseUserId: a taken or reserved userid gets a suggestion, and cannot be used"):
    val f = Fixture()
    val (_, _) = f.newSnallian("Alma")
    val code = f.invite(InviteFor.Person("Alma", None, None))
    val (c, d) = (f.connect(), TestClient())
    f.challenge(c)
    for (wanted, suggested) <- Seq("alma" -> "alma2", "bo" -> "bo", "admin" -> "admin2", "a" -> "a2") do
      assertEquals(f.answers(c, ToServer.CheckUserId(code, UserId(wanted))), Vector(ToClient.UserIdChecked(UserId(wanted), UserId(suggested))))
    for bad <- Seq("Å", "anna-karin") do isFailed(f.answers(c, ToServer.CheckUserId(code, UserId(bad))), BadUserId)
    isFailed(f.answers(c, ToServer.CheckUserId(InviteCode("guess"), UserId("alma"))), BadInvite) // strangers find out nothing
    for bad <- Seq(None, Some("alma"), Some("admin"), Some("Å"), Some("anna-karin"), Some("")) do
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

  test("mailAddress: a Snallian confirms an address with the code in the mail, and only the own clients are told"):
    val f = Fixture()
    val ((alma, almaIn), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    val (tablet, _) = f.accept(f.invite(InviteFor.NewClient(almaIn.snallian)), TestClient())
    assertEquals(f.answers(alma, ToServer.SetMail("Alma@Example.org", "sv")), Vector(ToClient.MailCodeSent("alma@example.org")))
    assertEquals(f.mails.last, Mail.Code("alma@example.org", "sv", UserId("alma"), f.lastCode))
    assertEquals(f.state.mails, Map.empty)
    val wrong = if f.lastCode == "000000" then "000001" else "000000"
    isFailed(f.answers(alma, ToServer.ConfirmMail(wrong)), BadMailCode)
    isFailed(f.answers(bo, ToServer.ConfirmMail(f.lastCode)), BadMailCode)
    val told = f.send(alma, ToServer.ConfirmMail(f.lastCode))
    assert(told.head.isInstanceOf[SaveMails])
    assertEquals(told.collect { case Send(to, ToClient.MailChanged(a)) => to -> a }.toMap, Map(alma -> Some("alma@example.org"), tablet -> Some("alma@example.org")))
    assertEquals(told.size, 3)
    isFailed(f.answers(alma, ToServer.ConfirmMail(f.lastCode)), BadMailCode) // it works once
    assert(f.send(tablet, ToServer.RemoveMail("alma@example.org")).contains(SaveMails(Seq.empty)))
    assertEquals(f.state.mails, Map.empty)

  test("mailAddress: a code cannot be guessed, and is soon too old"):
    val f = Fixture()
    val (alma, _) = f.newSnallian("Alma")
    f.answers(alma, ToServer.SetMail("alma@example.org", "en"))
    val wrong = if f.lastCode == "000000" then "000001" else "000000"
    for _ <- 1 to 5 do isFailed(f.answers(alma, ToServer.ConfirmMail(wrong)), BadMailCode)
    isFailed(f.answers(alma, ToServer.ConfirmMail(f.lastCode)), BadMailCode)
    f.answers(alma, ToServer.SetMail("alma@example.org", "en"))
    f.wait(days = 31.0 / 60 / 24)
    isFailed(f.answers(alma, ToServer.ConfirmMail(f.lastCode)), BadMailCode)
    for bad <- Seq("", "alma", "a@b.se\nBcc: c@d.se") do isFailed(f.answers(alma, ToServer.SetMail(bad, "en")), BadMessage)

  test("mailLimits: snallo cannot be used to fill the inbox of someone else"):
    val f = Fixture()
    val ((alma, _), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    for _ <- 1 to 5 do assertEquals(f.answers(alma, ToServer.SetMail("eve@example.org", "en")).size, 1)
    isFailed(f.answers(alma, ToServer.SetMail("other@example.org", "en")), TooManyMails) // too many from her
    isFailed(f.answers(bo, ToServer.SetMail("eve@example.org", "en")), TooManyMails)     // too many to her
    assertEquals(f.mails.size, 5)
    f.wait(days = 1)
    f.setMail(alma, "alma@example.org")
    assertEquals((1 to 7).map(_ => f.askForMailLink("alma@example.org").size), Seq(1, 1, 1, 1, 1, 0, 0))

  test("wayBack: a Snallian who has lost all clients gets a link by mail, and the other clients are told"):
    val f = Fixture()
    val (alma, almaIn) = f.newSnallian("Alma")
    assertEquals(f.askForMailLink("alma@example.org"), Seq.empty) // not known yet
    assertEquals(f.state.quota, MailQuota())                      // and does not fill the memory
    f.setMail(alma, "alma@example.org")
    val Seq((userId, code)) = f.askForMailLink("ALMA@example.org"): @unchecked
    assertEquals(userId, UserId("alma"))
    val (phone, c) = (TestClient(), f.connect())
    f.challenge(c)
    assertEquals(f.answers(c, ToServer.LookAtInvite(code)), Vector(ToClient.InviteFound(code, InviteInfo.ForClient("Alma"))))
    val effects = f.send(c, ToServer.AcceptInvite(code, phone.key, phone.sign(f.challenge(c)), None))
    assertEquals(effects.collectFirst { case Send(`c`, in: ToClient.SignedIn) => in.snallian }, Some(almaIn.snallian))
    for client <- Seq(alma, c) do
      assertEquals(effects.collect { case Send(`client`, ToClient.OwnClients(nbr, _)) => nbr }, Vector(2))
    assertEquals(effects.collect { case Send(`c`, ToClient.MailChanged(a)) => a }, Vector(Some("alma@example.org")))
    val stranger = f.connect()
    f.challenge(stranger)
    isFailed(f.answers(stranger, ToServer.LookAtInvite(code)), BadInvite) // it works once
    assertEquals(f.restored, f.state.registry)

  test("wayBack: a link in a mail is soon too old, and does not work when the address has been removed or replaced"):
    val f = Fixture()
    val ((alma, _), (bo, _)) = (f.newSnallian("Alma"), f.newSnallian("Bo"))
    for c <- Seq(alma, bo) do f.setMail(c, "family@example.org") // two can share an address
    val stranger = f.connect()
    f.challenge(stranger)
    def works(code: InviteCode) = f.answers(stranger, ToServer.LookAtInvite(code)).head.isInstanceOf[ToClient.InviteFound]
    val links = f.askForMailLink("family@example.org").toMap
    assertEquals(links.map((userId, code) => userId.value -> works(code)), Map("alma" -> true, "bo" -> true))
    f.send(alma, ToServer.RemoveMail("family@example.org"))
    assertEquals(links.map((userId, code) => userId.value -> works(code)), Map("alma" -> false, "bo" -> true))
    f.setMail(bo, "bo@example.org")
    assert(!works(links(UserId("bo"))))
    val Seq((_, last)) = f.askForMailLink("bo@example.org"): @unchecked
    assert(works(last))
    f.wait(days = 61.0 / 60 / 24)
    assert(!works(last))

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
    assertEquals(f.answers(c, ToServer.SignIn(in.client, almasPhone.sign(f.challenge(c)))).head, in)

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
    assertEquals(f.answers(c, ToServer.SignIn(in.client, signature)).head, in)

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
