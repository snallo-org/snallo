package snallo.client

import snallo.*

class ClientCoreSuite extends munit.FunSuite:
  import ClientCore.*

  private val (alma, bo) = (Snallian(SnallianId("m1"), UserId("alma"), "Alma"), Snallian(SnallianId("m2"), UserId("bo"), "Bo"))
  private def leaf(id: String, path: String, members: Snallian*) =
    Leaf(LeafId(id), Path.read(path).get, LeafType.Channel, members.headOption.map(_.id), members.map(_.id))
  private val family = leaf("c1", "/snallian/alma/family", alma, bo)
  private val almasMe = leaf("c2", "/snallian/alma/me", alma)
  private val help = leaf("c3", "/snallo/help")
  private val profile = Profile(alma.userId, alma.name)
  private val (code, otherCode) = (InviteCode("code"), InviteCode("other"))
  private val client = ClientId("d1")
  private val challenge = Challenge("random")
  private val signedIn = ToClient.SignedIn(alma.id, client, Seq(alma, bo), Seq(Tree.home(alma.userId)), Seq(family), Seq.empty)
  private val saved = SavedAccess(code, Some(client))

  private def snalled(nr: Long, by: Snallian = bo, sendId: String = "x") =
    Entry(EntryNr(nr), Event.Snalled(by.id, Millis(nr), SendId(sendId), Content.Plain(s"nr $nr")))
  private def entries(nrs: Iterable[Int], lastNr: Int) =
    ToClient.Entries(family.id, nrs.toSeq.map(snalled(_)), EntryNr(lastNr))

  /** A client where the test decides what time it is and what the server says. */
  private class Fixture:
    var now = 1_000_000L
    var state = ClientState()

    def receive(input: Input): Vector[Effect] =
      val (next, effects) = ClientCore.receive(state, input, now)
      state = next
      effects

    def hear(message: ToClient): Vector[Effect] = receive(Input.Received(message))
    def sent(effects: Vector[Effect]): Vector[ToServer] = effects.collect { case Effect.Send(m) => m }
    def write(sendId: String): Vector[ToServer] = sent(receive(Input.Write(family.id, SendId(sendId), s"text $sendId")))
    def nrs: Vector[Long] = state.history(family.id).entries.map(_.nr.value)

    def after(ms: Long): Vector[Effect] =
      now += ms
      receive(Input.Tick)

    /** From an open connection until the server has accepted the client. */
    def signIn(): Vector[Effect] =
      assertEquals(receive(Input.Opened), Vector(Effect.Send(ToServer.Hello(Protocol.Version))))
      assertEquals(hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true)), Vector(Effect.Sign(challenge)))
      assertEquals(sent(receive(Input.Signed(challenge, PublicKey("key"), Signature("signature")))).size, 1)
      hear(signedIn)

  private def online(lastNr: Int = 0): Fixture =
    val f = Fixture()
    assertEquals(f.receive(Input.Started(Some(saved), None)), Vector(Effect.Connect))
    f.signIn()
    f.hear(entries((lastNr - PageSize + 1).max(1) to lastNr, lastNr))
    f

  /** From a link that has been opened until the server has told what it is for. */
  private def invited(invite: InviteInfo): Fixture =
    val f = Fixture()
    assertEquals(f.receive(Input.Started(None, Some(code))), Vector(Effect.Connect))
    assertEquals(f.state.access, Access.Invited(code, None))
    f.receive(Input.Opened)
    assertEquals(f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true)), Vector(Effect.Send(ToServer.LookAtInvite(code))))
    f.hear(ToClient.InviteFound(code, invite))
    assertEquals(f.state.access, Access.Invited(code, Some(invite)))
    f

  test("inviteLink: the link is not used until the person says yes, and the key is saved before it is used"):
    val f = invited(InviteInfo.ForPerson(Some("Bo"), Some(family.path)))
    assertEquals(f.after(120_000), Vector.empty) // it may take some time to choose a name
    assertEquals(f.receive(Input.Join(Some(profile))), Vector(Effect.CreateKey(code)))
    assertEquals(f.receive(Input.KeySaved(code)), Vector(Effect.Sign(challenge)))
    val (key, signature) = (PublicKey("key"), Signature("signature"))
    assertEquals(f.receive(Input.Signed(challenge, key, signature)), Vector(Effect.Send(ToServer.AcceptInvite(code, key, signature, Some(profile)))))
    assertEquals(f.hear(signedIn), Vector(Effect.SaveClient(client), Effect.ForgetLink, Effect.Send(ToServer.ReadLatest(family.id, PageSize))))
    assertEquals(f.state.access, Access.Joined(client))
    assertEquals(f.state.leaf, Some(family)) // the leaf of the invitation, and not one's own
    assert(f.state.isOnline)

  test("inviteLink: if the connection is lost while the person chooses a name, it comes back by itself"):
    val f = invited(InviteInfo.ForPerson(None, None))
    f.receive(Input.CheckUserId(alma.userId))
    f.receive(Input.Closed)
    assertEquals(f.receive(Input.CheckUserId(bo.userId)), Vector.empty)
    assertEquals(f.after(1000), Vector(Effect.Connect))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    val question = Vector(Effect.Send(ToServer.CheckUserId(code, bo.userId)))
    assertEquals(f.hear(ToClient.InviteFound(code, InviteInfo.ForPerson(None, None))), question)
    f.receive(Input.Closed)
    f.receive(Input.Join(Some(profile)))
    assertEquals(f.receive(Input.KeySaved(code)), Vector(Effect.Connect))

  test("chooseUserId: the client asks if a userid is free, and the person chooses again if someone else was quicker"):
    val f = invited(InviteInfo.ForPerson(None, None))
    assertEquals(f.receive(Input.CheckUserId(alma.userId)), Vector(Effect.Send(ToServer.CheckUserId(code, alma.userId))))
    f.hear(ToClient.UserIdChecked(alma.userId, UserId("alma2")))
    assertEquals(f.state.checkedUserId.map(_.isFree), Some(false))
    f.receive(Input.Join(Some(profile)))
    f.receive(Input.KeySaved(code))
    f.receive(Input.Signed(challenge, PublicKey("key"), Signature("signature")))
    assertEquals(f.hear(ToClient.Failed(Reason.BadUserId, None)), Vector(Effect.Disconnect, Effect.Connect))
    assertEquals(f.state.access, Access.Invited(code, None))
    assertEquals(f.state.profile, Some(profile)) // still in the form

  test("linkWorksOnce: a link that cannot be used is refused before the person has chosen a name"):
    val f = Fixture()
    f.receive(Input.Started(None, Some(code)))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    f.hear(ToClient.Failed(Reason.BadInvite, None))
    assertEquals(f.state.access, Access.Refused(Reason.BadInvite))

  test("choosePlace: a branch leads to a leaf in it, and without a place one's own channel is shown"):
    val f = online()
    f.state = f.state.copy(leaves = Vector(help, family, almasMe))
    def shown(path: String) = { f.receive(Input.GoTo(Path.read(path))); f.state.leaf.map(_.path.text) }
    assertEquals(f.state.leaf, Some(almasMe))
    for (path, expected) <- Seq(
      "/snallian/alma/family" -> "/snallian/alma/family", "/snallian/alma" -> "/snallian/alma/me", "/snallian" -> "/snallian/alma/me",
      "/snallo" -> "/snallo/help", "/" -> "/snallian/alma/me",
    ) do assertEquals(shown(path), Some(expected), path)
    for path <- Seq("/snallian/bo", "/snallian/alma/other", "/open", "/snallian/alma/me/me") do assertEquals(shown(path), None, path)

  test("channelOwner: the user comes to a new channel when it has been created, also if the answer was lost"):
    val path = family.path
    for isLost <- Seq(false, true) do
      val f = online()
      f.state = f.state.copy(leaves = Vector(almasMe))
      assertEquals(f.receive(Input.CreateChannel(path)), Vector(Effect.Send(ToServer.CreateLeaf(path, LeafType.Channel))))
      assertEquals(f.state.leaf, Some(almasMe))
      if isLost then { f.receive(Input.Closed); f.after(1000); f.signIn() }
      else assertEquals(f.sent(f.hear(ToClient.LeafChanged(family))), Vector(ToServer.ReadLatest(family.id, PageSize)))
      assertEquals((f.state.leaf, f.state.notice), (Some(family), None))
      f.receive(Input.GoTo(None))
      assertEquals(f.receive(Input.CreateChannel(path)), Vector.empty) // it is there already
      assertEquals(f.state.place, Some(path))

  test("renameChannel: the user stays in the channel, and the old path still leads there"):
    val f = online()
    f.state = f.state.copy(leaves = Vector(almasMe, family))
    f.receive(Input.GoTo(Some(family.path)))
    assert(f.state.canRename(family) && !f.state.canRename(almasMe) && !f.state.canRename(help))
    assert(!f.state.copy(branches = Vector.empty).canRename(family) && !f.state.copy(me = Some(bo.id)).canRename(family))
    assertEquals(f.receive(Input.Rename(family.id, "cousins")), Vector(Effect.Send(ToServer.RenameLeaf(family.id, "cousins"))))
    val renamed = family.movedTo(family.path.branch / "cousins")
    assertEquals(f.hear(ToClient.LeafChanged(renamed)), Vector.empty)
    assertEquals(f.state.leaf, Some(renamed))
    f.receive(Input.GoTo(None))
    for path <- Seq(renamed.path, family.path) do
      f.receive(Input.GoTo(Some(path)))
      assertEquals(f.state.leaf, Some(renamed))
    // Someone who has said yes to the old name comes there too.
    val invited = online()
    invited.state = invited.state.copy(leaves = Vector(almasMe), awaited = Some(family.path))
    invited.hear(ToClient.LeafChanged(renamed))
    assertEquals(invited.state.leaf, Some(renamed))

  private val direct = Leaf(LeafId("c8"), Tree.direct(alma.userId, bo.userId), LeafType.Channel, None, Seq(bo.id, alma.id))

  test("directMessage: the user asks once, and comes to the channel when choosing the same name after a yes"):
    val f = online()
    f.receive(Input.GoTo(Some(family.path)))
    assertEquals(f.receive(Input.GoDirect(bo.id)), Vector(Effect.Send(ToServer.AskDirect(bo.id))))
    f.hear(ToClient.DirectQuestions(Seq.empty, Seq(bo.id)))
    assertEquals(f.state.direct(bo.id), Direct.WaitsForOther)
    assertEquals(f.receive(Input.GoDirect(bo.id)), Vector.empty)
    f.hear(ToClient.LeafChanged(direct))
    f.hear(ToClient.DirectQuestions(Seq.empty, Seq.empty))
    assertEquals(f.state.leaf, Some(family)) // the user may be writing something
    assertEquals(f.receive(Input.GoDirect(bo.id)), Vector.empty)
    assertEquals(f.state.leaf, Some(direct))

  test("directMessage: the user who says yes comes to the channel, and a no changes nothing"):
    for isYes <- Seq(true, false) do
      val f = online()
      f.receive(Input.GoTo(Some(family.path)))
      f.hear(ToClient.DirectQuestions(Seq(bo.id), Seq.empty))
      assertEquals(f.state.direct(bo.id), Direct.WaitsForMe)
      assertEquals(f.receive(Input.AnswerDirect(bo.id, isYes)), Vector(Effect.Send(ToServer.AnswerDirect(bo.id, isYes))))
      if isYes then f.hear(ToClient.LeafChanged(direct))
      f.hear(ToClient.DirectQuestions(Seq.empty, Seq.empty))
      assertEquals(f.state.leaf, Some(if isYes then direct else family))
      assertEquals(f.state.awaited, None)

  test("directMessage: the user closes the channel, and stays there"):
    val f = online()
    f.state = f.state.copy(leaves = Vector(almasMe, direct))
    f.receive(Input.GoTo(Some(direct.path)))
    assertEquals(f.receive(Input.CloseDirect(direct.id)), Vector(Effect.Send(ToServer.CloseDirect(direct.id))))
    f.hear(ToClient.LeafChanged(direct.closed(alma.id)))
    assertEquals(f.state.leaf.map(_.closedBy), Some(Seq(alma.id)))
    assertEquals(f.receive(Input.OpenDirect(direct.id)), Vector(Effect.Send(ToServer.OpenDirect(direct.id))))

  test("directMessage: at the address of a direct channel that is not there, the user can ask if the other is known"):
    val f = online()
    def candidate(path: String) = { f.receive(Input.GoTo(Path.read(path))); f.state.directAtPlace }
    assertEquals(candidate("/snallian/alma/dm/bo"), Some(bo))
    for path <- Seq("/snallian/alma/dm/eve", "/snallian/alma/dm/alma", "/snallian/bo/dm/alma", "/snallian/alma/family") do assertEquals(candidate(path), None, path)
    f.state = f.state.copy(leaves = f.state.leaves :+ direct)
    assertEquals(candidate("/snallian/alma/dm/bo"), None)
    assertEquals(f.state.leaf, Some(direct))

  test("channelOwner: the user is told if a channel could not be created, or if it is not known"):
    val (refused, lost) = (online(), online())
    for f <- Seq(refused, lost) do f.receive(Input.CreateChannel(Tree.home(alma.userId) / "other"))
    refused.hear(ToClient.Failed(Reason.PathTaken, None))
    assertEquals((refused.state.notice, refused.state.awaited), (Some(Notice.NotDone(Reason.PathTaken)), None))
    lost.receive(Input.Closed); lost.after(1000); lost.signIn()
    assertEquals((lost.state.notice, lost.state.awaited), (Some(Notice.NoAnswer), None))

  test("inviteToChannel: someone who already is a Snallian is asked before joining a channel"):
    def opened(): Fixture =
      val f = Fixture()
      f.receive(Input.Started(Some(saved), Some(otherCode)))
      assert(f.sent(f.signIn()).contains(ToServer.LookAtInvite(otherCode)))
      f
    val path = Path.read("/snallian/bo/party").get
    val f = opened()
    assertEquals(f.hear(ToClient.InviteFound(otherCode, InviteInfo.ForPerson(Some("Bo"), Some(path)))), Vector(Effect.ForgetLink))
    assertEquals(f.state.offer, Some(Offer(otherCode, Some("Bo"), path)))
    assertEquals(f.receive(Input.AcceptOffer), Vector(Effect.Send(ToServer.JoinLeaf(otherCode))))
    val party = leaf("c9", path.text, bo, alma)
    f.hear(ToClient.LeafChanged(party))
    assertEquals((f.state.leaf, f.state.offer), (Some(party), None))

    val declined = opened()
    declined.hear(ToClient.InviteFound(otherCode, InviteInfo.ForPerson(Some("Bo"), Some(path))))
    assertEquals(declined.receive(Input.DeclineOffer), Vector.empty)
    assertEquals(declined.state.offer, None)

    val member = opened()
    member.hear(ToClient.InviteFound(otherCode, InviteInfo.ForPerson(None, Some(family.path))))
    assertEquals((member.state.leaf, member.state.offer), (Some(family), None))

    val tooLate = opened()
    assertEquals(tooLate.hear(ToClient.Failed(Reason.BadInvite, None)), Vector(Effect.ForgetLink))
    assertEquals(tooLate.state.notice, Some(Notice.NotDone(Reason.BadInvite)))

  private def entry(nr: Long) = Entry(EntryNr(nr), Event.Snalled(bo.id, Millis(nr), SendId(s"$nr"), Content.Plain("hi")))

  test("unreadElsewhere: what is new in another leaf is unread until it has been seen on some client"):
    val f = online()
    f.state = f.state.copy(leaves = Vector(almasMe, family))
    f.hear(ToClient.Entries(family.id, Seq(entry(1), entry(2)), EntryNr(2)))
    assertEquals((f.state.nbrOfUnread(family.id), f.state.nbrOfUnread, f.state.hasUnreadElsewhere), (2L, 2L, true))
    f.receive(Input.GoTo(Some(family.path)))
    assert(!f.state.hasUnreadElsewhere) // it is shown, but maybe not all of it
    assertEquals(f.receive(Input.Seen(family.id, EntryNr(1))), Vector(Effect.Send(ToServer.MarkRead(family.id, EntryNr(1)))))
    assertEquals(f.receive(Input.Seen(family.id, EntryNr(1))), Vector.empty) // once is enough
    assertEquals(f.state.nbrOfUnread, 1L)
    f.hear(ToClient.MarkedRead(family.id, EntryNr(2))) // on the phone
    assertEquals(f.state.nbrOfUnread, 0L)
    f.hear(ToClient.MarkedRead(family.id, EntryNr(1))) // a late answer
    assertEquals(f.state.nbrOfUnread, 0L)

  test("editSnall, deleteSnall: a change is shown in the snall itself, and is not something new to read"):
    val f = online()
    f.hear(ToClient.Entries(family.id, Seq(entry(1), entry(2)), EntryNr(2)))
    f.receive(Input.Seen(family.id, EntryNr(1)))
    def contents = f.state.history(family.id).entries.map(_.event).collect { case s: Event.Snalled => s.content }
    f.hear(ToClient.Entries(family.id, Seq(Entry(EntryNr(3), Event.Edited(bo.id, Millis(3), EntryNr(1), Content.Plain("ho")))), EntryNr(3)))
    assertEquals(contents, Vector(Content.Plain("ho"), Content.Plain("hi")))
    assertEquals(f.state.nbrOfUnread, 1L)
    f.hear(ToClient.Entries(family.id, Seq(Entry(EntryNr(4), Event.Deleted(bo.id, Millis(4), EntryNr(1)))), EntryNr(4)))
    assertEquals(contents, Vector(Content.Deleted(Millis(4)), Content.Plain("hi")))
    assertEquals(f.state.nbrOfUnread, 1L)
    f.receive(Input.Seen(family.id, EntryNr(2)))
    assertEquals(f.state.nbrOfUnread, 0L)

  test("editSnall, deleteSnall: only with a connection, and never with an empty text"):
    val f = online()
    val nr = EntryNr(1)
    assertEquals(f.sent(f.receive(Input.Edit(family.id, nr, "ho"))), Vector(ToServer.EditSnall(family.id, nr, Content.Plain("ho"))))
    assertEquals(f.sent(f.receive(Input.Delete(family.id, nr))), Vector(ToServer.DeleteSnall(family.id, nr)))
    assertEquals(f.receive(Input.Edit(family.id, nr, " ")), Vector.empty)
    f.receive(Input.Closed)
    for input <- Seq(Input.Edit(family.id, nr, "ho"), Input.Delete(family.id, nr)) do assertEquals(f.sent(f.receive(input)), Vector.empty)

  test("unreadElsewhere: what was seen without a connection is told when it is back"):
    val f = online()
    f.hear(ToClient.Entries(family.id, Seq(entry(1), entry(2)), EntryNr(2)))
    f.receive(Input.Closed)
    assertEquals(f.receive(Input.Seen(family.id, EntryNr(2))), Vector.empty)
    f.after(1000)
    assert(f.sent(f.signIn()).contains(ToServer.MarkRead(family.id, EntryNr(2))))
    assertEquals(f.state.nbrOfUnread, 0L)

  test("inviteToChannel: a new member is shown without reading the channel again"):
    val f = online()
    val cia = Snallian(SnallianId("m3"), UserId("cia"), "Cia")
    f.hear(ToClient.Introduced(Seq(cia, bo.copy(name = "Bosse"))))
    assertEquals(f.hear(ToClient.LeafChanged(family.copy(members = family.members :+ cia.id))), Vector.empty)
    assertEquals(f.state.leaves.flatMap(_.members).flatMap(f.state.snallian).map(_.name), Vector("Alma", "Bosse", "Cia"))

  test("inviteLink: if the answer never comes, the same code and key are used again, also after a restart"):
    val f = Fixture()
    f.receive(Input.Started(Some(SavedAccess(code, None)), None))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    val (key, signature) = (PublicKey("key"), Signature("signature"))
    val join = Vector(Effect.Send(ToServer.AcceptInvite(code, key, signature, None)))
    assertEquals(f.receive(Input.Signed(challenge, key, signature)), join)
    f.receive(Input.Closed)
    assertEquals(f.after(1000), Vector(Effect.Connect))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    assertEquals(f.receive(Input.Signed(challenge, key, signature)), join)

  test("linkWorksOnce: a refused link is not tried again, but another link can be used"):
    val f = Fixture()
    f.receive(Input.Started(Some(SavedAccess(code, None)), Some(code)))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    assertEquals(f.hear(ToClient.Failed(Reason.BadInvite, None)), Vector(Effect.Disconnect))
    assertEquals(f.state.access, Access.Refused(Reason.BadInvite))
    assertEquals(f.after(100_000), Vector.empty)
    assertEquals(f.receive(Input.WokeUp), Vector.empty)
    f.receive(Input.Started(Some(SavedAccess(code, None)), Some(otherCode)))
    assertEquals(f.state.access, Access.Invited(otherCode))

  test("clientKey: a client that has joined does not use up a link that is meant for someone else"):
    val f = Fixture()
    f.receive(Input.Started(Some(saved), Some(otherCode)))
    f.signIn()
    assertEquals(f.hear(ToClient.InviteFound(otherCode, InviteInfo.ForClient("Bo"))), Vector(Effect.ForgetLink))
    assertEquals(f.state.notice, Some(Notice.LinkNotUsed))
    assertEquals(f.state.access, Access.Joined(client))
    val again = Fixture()
    again.receive(Input.Started(Some(saved), Some(code))) // its own old link
    again.signIn()
    assertEquals(again.state.notice, None)

  test("clientKey: a client that the server does not know can join with a new link"):
    val f = Fixture()
    f.receive(Input.Started(Some(saved), Some(otherCode)))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    f.hear(ToClient.Failed(Reason.UnknownClient, None))
    assertEquals(f.state.access, Access.Invited(otherCode))

  test("a signature that comes too late is not sent"):
    val f = Fixture()
    f.receive(Input.Started(Some(saved), None))
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    f.receive(Input.Closed)
    assertEquals(f.receive(Input.Signed(challenge, PublicKey("key"), Signature("s"))), Vector.empty)

  test("familyChannel: a snall waits until the server has confirmed it"):
    val f = online()
    assertEquals(f.write("1"), Vector(ToServer.Snall(family.id, SendId("1"), Content.Plain("text 1"))))
    assertEquals(f.state.outbox.map(_.sendId.value), Vector("1"))
    f.hear(ToClient.Entries(family.id, Seq(snalled(1, by = bo, sendId = "1")), EntryNr(1))) // the same id, but from Bo
    assertEquals(f.state.outbox.size, 1)
    f.hear(ToClient.Entries(family.id, Seq(snalled(2, by = alma, sendId = "1")), EntryNr(2)))
    assertEquals(f.state.outbox, Vector.empty)
    assertEquals(f.nrs, Vector(1L, 2L))

  test("sendAgainSafely: what is written while offline, or not confirmed, is sent in order when the client is back"):
    val f = online()
    f.write("1")
    f.receive(Input.Closed)
    assertEquals(f.write("2"), Vector.empty)
    assertEquals(f.after(1000), Vector(Effect.Connect))
    assertEquals(f.sent(f.signIn()).collect { case ToServer.Snall(_, id, _) => id.value }, Vector("1", "2"))

  test("familyChannel: a refused snall is not sent again, and can be removed"):
    val f = online()
    f.write("1")
    f.receive(Input.Discard(SendId("1")))
    assertEquals(f.state.outbox.size, 1) // it is on its way, so it is too late
    f.hear(ToClient.Failed(Reason.BadMessage, Some(SendId("1"))))
    assertEquals(f.state.outbox.map(_.problem), Vector(Some(Reason.BadMessage)))
    f.receive(Input.Closed)
    f.after(1000)
    assertEquals(f.sent(f.signIn()).collect { case p: ToServer.Snall => p }, Vector.empty)
    f.receive(Input.Discard(SendId("1")))
    assertEquals(f.state.outbox, Vector.empty)

  test("savedHistory: after a break, the client asks until it has everything"):
    val f = online(lastNr = 10)
    f.receive(Input.Closed)
    f.after(1000)
    assertEquals(f.sent(f.signIn()), Vector(ToServer.ReadAfter(family.id, EntryNr(10), PageSize)))
    assertEquals(f.sent(f.hear(entries(11 to 210, 300))), Vector(ToServer.ReadAfter(family.id, EntryNr(210), PageSize)))
    assertEquals(f.sent(f.hear(entries(Seq(301), 301))), Vector.empty) // new, and leaves a gap: it has already asked
    assertEquals(f.sent(f.hear(entries(211 to 301, 301))), Vector.empty)
    assertEquals(f.nrs, (1L to 301L).toVector)

  test("savedHistory: earlier entries are fetched when the Snallian asks for them"):
    val f = online(lastNr = 120)
    assertEquals(f.nrs, (71L to 120L).toVector)
    assert(f.state.history(family.id).hasEarlier)
    for _ <- 1 to 2 do // pressing twice does no harm
      assertEquals(f.sent(f.receive(Input.ReadEarlier(family.id))), Vector(ToServer.ReadBefore(family.id, EntryNr(71), PageSize)))
    for _ <- 1 to 2 do f.hear(entries(21 to 70, 120))
    f.hear(entries(1 to 20, 120))
    assertEquals(f.nrs, (1L to 120L).toVector)
    assert(!f.state.history(family.id).hasEarlier)

  test("savedHistory: if the server has less than before, the client starts again from what it has"):
    val f = online(lastNr = 10)
    assertEquals(f.sent(f.hear(entries(Seq.empty, 5))), Vector(ToServer.ReadLatest(family.id, PageSize)))
    f.hear(entries(1 to 5, 5))
    assertEquals(f.nrs, (1L to 5L).toVector)

  test("the client waits longer for each failed attempt, but tries at once when the phone wakes up"):
    val f = online()
    f.receive(Input.Closed)
    val delays = (1 to 7).map: _ =>
      val start = f.now
      while f.after(1000) != Vector(Effect.Connect) do ()
      f.receive(Input.Closed)
      (f.now - start) / 1000
    assertEquals(delays, Vector(1L, 2L, 4L, 8L, 16L, 30L, 30L))
    assertEquals(f.receive(Input.WokeUp), Vector(Effect.Connect))
    f.signIn()
    f.hear(entries(Seq.empty, 0))
    f.receive(Input.Closed)
    assertEquals(f.after(1000), Vector(Effect.Connect))

  test("a slow network gets more time after each failed attempt, also when it is the history that is slow"):
    val f = online()
    f.receive(Input.Closed)
    f.after(1000)
    f.signIn() // but the answer about the history does not come
    assertEquals(f.after(AnswerTimeout * 2), Vector.empty)
    assertEquals(f.after(1), Vector(Effect.Disconnect))
    f.after(30_000)
    f.signIn()
    assertEquals(f.after(AnswerTimeout * 3), Vector.empty)
    assertEquals(f.after(1), Vector(Effect.Disconnect))

  test("an attempt that was going on when the phone fell asleep is started over when it wakes up"):
    val f = online()
    f.receive(Input.Closed)
    f.after(1000)
    assertEquals(f.receive(Input.WokeUp), Vector.empty) // it has just started
    f.now += 60_000
    assertEquals(f.receive(Input.WokeUp), Vector(Effect.Disconnect, Effect.Connect))
    assertEquals(f.after(1000), Vector.empty)

  test("sendAgainSafely: what was not sent before the page was closed is sent the next time, but not as another Snallian"):
    val unsent = Vector(Outgoing(family.id, SendId("1"), Content.Plain("hi")))
    val f = Fixture()
    f.receive(Input.Started(Some(saved), None, None, unsent))
    assertEquals(f.sent(f.signIn()).collect { case ToServer.Snall(_, id, _) => id.value }, Vector("1"))
    val other = Fixture()
    other.receive(Input.Started(None, Some(code), None, unsent))
    other.receive(Input.KeySaved(code))
    assertEquals(other.state.outbox, Vector.empty)

  test("inviteLink: a Snallian is told if the connection is lost before the invitation has come"):
    val f = online()
    f.receive(Input.Invite(family.id, "Cai"))
    assertEquals(f.receive(Input.Invite(family.id, "Cai")), Vector.empty) // one at a time
    f.receive(Input.Closed)
    assertEquals(f.state.notice, Some(Notice.NoAnswer))
    assertEquals(f.state.inviting, None)

  test("clientKey: if the key on the client does not work, a new link can be used"):
    for (link, expected) <- Seq(Some(otherCode) -> Access.Invited(otherCode), None -> Access.Refused(Reason.BadSignature)) do
      val f = Fixture()
      f.receive(Input.Started(Some(saved), link))
      f.receive(Input.Opened)
      f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
      f.receive(Input.CannotSign)
      assertEquals(f.state.access, expected)

  test("a connection that does not answer is replaced, wherever it stops"):
    def isReplaced(f: Fixture) =
      assertEquals(f.after(AnswerTimeout * (1 + f.state.nbrOfFailedAttempts.min(3))), Vector.empty)
      assertEquals(f.after(1), Vector(Effect.Disconnect))
      assertEquals(f.after(30_000), Vector(Effect.Connect))
    val f = Fixture()
    f.receive(Input.Started(Some(saved), None))
    isReplaced(f)
    f.receive(Input.Opened)
    isReplaced(f)
    f.receive(Input.Opened)
    f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
    isReplaced(f)
    f.signIn()
    f.hear(entries(Seq.empty, 0))
    f.write("1")
    isReplaced(f)

  test("a quiet connection is checked, and one that has been asleep for long is replaced at once"):
    val f = online(lastNr = 3)
    val question = Vector(Effect.Send(ToServer.ReadAfter(family.id, EntryNr(3), PageSize)))
    assertEquals(f.after(QuietTime), Vector.empty)
    assertEquals(f.after(1), question)
    f.hear(entries(Seq.empty, 3))
    assertEquals(f.receive(Input.WokeUp), question)
    f.hear(entries(Seq.empty, 3))
    f.now += DeadTime + 1
    assertEquals(f.receive(Input.WokeUp), Vector(Effect.Disconnect, Effect.Connect))

  test("inviteLink: an invitation is shown until it is closed, and a refusal is told"):
    val f = online()
    assertEquals(f.sent(f.receive(Input.Invite(family.id, "Cai"))), Vector(ToServer.Invite(family.id, "Cai")))
    f.hear(ToClient.Invited("Cai", otherCode))
    assertEquals(f.state.invitation, Some(Invitation(Invitee.Person("Cai"), otherCode)))
    f.receive(Input.CloseInvitation)
    assertEquals(f.state.invitation, None)
    f.hear(ToClient.Failed(Reason.NotAllowed, None))
    assertEquals(f.state.notice, Some(Notice.NotDone(Reason.NotAllowed)))

  test("inviteGroup: the owner gets a link, sees how many have joined, and can close it"):
    val f = online()
    assertEquals(f.receive(Input.InviteGroup(family.id, 40)), Vector(Effect.Send(ToServer.InviteGroup(family.id, 40))))
    f.hear(ToClient.Invited(family.path.text, otherCode))
    assertEquals(f.state.invitation, Some(Invitation(Invitee.Group(40), otherCode)))
    val invite = GroupInvite(otherCode, maxNbrOfPeople = 40, nbrOfJoined = 3, until = Millis(0))
    f.hear(ToClient.GroupInviteChanged(family.id, Some(invite)))
    assertEquals(f.state.groupInvites, Map(family.id -> invite))
    f.receive(Input.CloseInvitation)
    f.receive(Input.ShowGroupInvite(family.id))
    assertEquals(f.state.invitation, Some(Invitation(Invitee.Group(40), otherCode)))
    assertEquals(f.receive(Input.CloseGroupInvite(family.id)), Vector(Effect.Send(ToServer.CloseGroupInvite(family.id))))
    f.hear(ToClient.GroupInviteChanged(family.id, None))
    assertEquals(f.state.groupInvites, Map.empty)

  test("mailAddress: the user confirms an address with a code, and is told if it was wrong"):
    val f = online()
    assertEquals(f.receive(Input.SetMail("alma", "sv")), Vector.empty)
    assertEquals(f.sent(f.receive(Input.SetMail("alma@example.org", "sv"))), Vector(ToServer.SetMail("alma@example.org", "sv")))
    f.hear(ToClient.MailCodeSent("alma@example.org"))
    assertEquals(f.state.mailToConfirm, Some("alma@example.org"))
    f.receive(Input.ConfirmMail("000000"))
    f.hear(ToClient.Failed(Reason.BadMailCode, None))
    assertEquals((f.state.mailProblem, f.state.notice), (Some(Reason.BadMailCode), None))
    f.receive(Input.ConfirmMail("123456"))
    assertEquals(f.state.mailProblem, None)
    f.hear(ToClient.MailChanged(Some("alma@example.org")))
    assertEquals((f.state.mail, f.state.mailToConfirm), (Some("alma@example.org"), None))
    assertEquals(f.receive(Input.RemoveMail), Vector(Effect.Send(ToServer.RemoveMail("alma@example.org"))))
    f.hear(ToClient.MailChanged(None))
    assertEquals(f.state.mail, None)

  test("addOwnClient: the user is told about a new client, also one that came while this one was away"):
    val f = online()
    f.hear(ToClient.OwnClients(1, Millis(1)))
    assertEquals(f.state.notice, None)
    f.receive(Input.Closed)
    f.after(2000)
    f.signIn()
    f.hear(ToClient.OwnClients(2, Millis(2)))
    assertEquals(f.state.notice, Some(Notice.NewClient))
    for (known, notice) <- Seq(Some(1) -> Some(Notice.NewClient), Some(2) -> None, None -> None) do
      val opened = Fixture() // the page was closed for a while
      opened.receive(Input.Started(Some(saved), None, nbrOfKnownClients = known))
      opened.signIn()
      opened.hear(ToClient.OwnClients(2, Millis(2)))
      assertEquals(opened.state.notice, notice)
    val other = invited(InviteInfo.ForClient("Alma")) // what is known is about someone who used this web browser before
    other.state = other.state.copy(nbrOfKnownClients = Some(1))
    other.receive(Input.Join(None))
    other.receive(Input.KeySaved(code))
    other.receive(Input.Signed(challenge, PublicKey("key"), Signature("signature")))
    other.hear(signedIn)
    other.hear(ToClient.OwnClients(2, Millis(2)))
    assertEquals(other.state.notice, None)

  test("wayBack: someone without a client connects only to ask for a link by mail"):
    for (link, access) <- Seq(None -> Access.NoInvitation, Some(code) -> Access.Refused(Reason.BadInvite)) do
      val f = Fixture()
      f.receive(Input.Started(None, link))
      if link.isDefined then
        f.receive(Input.Opened)
        f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
        f.hear(ToClient.Failed(Reason.BadInvite, None))
      assertEquals(f.state.access, access)
      val ask = Input.AskForWayBack("alma@example.org", "sv")
      assertEquals(f.receive(ask).last, Effect.Connect)
      assertEquals(f.receive(ask), Vector.empty)
      f.receive(Input.Closed) // it tries again
      assertEquals(f.after(2000), Vector(Effect.Connect))
      f.receive(Input.Opened)
      val asked = f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true))
      assertEquals(asked, Vector(Effect.Send(ToServer.AskForMailLink("alma@example.org", "sv"))))
      assertEquals(f.hear(ToClient.MailLinkAsked("alma@example.org")), Vector(Effect.Disconnect))
      assertEquals(f.state.wayBack, Some(WayBack.Asked("alma@example.org")))
      assertEquals(f.after(100_000), Vector.empty)
      assertEquals(f.state.access, access)

  test("wayBack: a server that cannot send mail"):
    val f = Fixture()
    f.receive(Input.Started(None, None))
    f.receive(Input.AskForWayBack("alma@example.org", "sv"))
    f.receive(Input.Opened)
    assertEquals(f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = false)), Vector(Effect.Disconnect))
    assertEquals(f.state.wayBack, Some(WayBack.Impossible))
    assertEquals(f.after(100_000), Vector.empty)

  test("newVersion: the client goes on as usual, and is loaded again when the server has another build"):
    def effects(build: String) =
      val f = Fixture()
      f.receive(Input.Started(Some(saved), None))
      f.receive(Input.Opened)
      f.hear(ToClient.Welcome(Protocol.Version, challenge, canMail = true, build))
    val sign = Effect.Sign(challenge)
    assertEquals(effects(Build.Id), Vector(sign))
    assertEquals(effects(""), Vector(sign)) // an older server, that does not tell
    assertEquals(effects("v9.9.9-new"), Vector(sign, Effect.LoadAgain(Some("v9.9.9-new"))))

  test("protocolVersion: a client that is too old does not go on trying"):
    val f = Fixture()
    f.receive(Input.Started(Some(saved), None))
    f.receive(Input.Opened)
    assertEquals(f.hear(ToClient.Failed(Reason.WrongVersion, None)), Vector(Effect.Disconnect, Effect.LoadAgain(None)))
    assertEquals(f.state.access, Access.Refused(Reason.WrongVersion))
    assertEquals(f.after(100_000), Vector.empty)

  test("whatever happens to the network, every snall ends up once in every client, in the same order"):
    for seed <- 1 to 300 do
      val random = java.util.Random(seed)
      val nbrOfClients = 3
      val clients = Vector.fill(nbrOfClients)(Fixture())
      val snallians = Vector.tabulate(nbrOfClients)(i => Snallian(SnallianId(s"m$i"), UserId(s"user$i"), s"Snallian $i"))
      var log = EventLog()
      var nbrOfChanges = 0
      // Messages on their way in each direction. Losing a connection empties both.
      val toServer = Array.fill(nbrOfClients)(Vector.empty[ToServer])
      val toClient = Array.fill(nbrOfClients)(Vector.empty[ToClient])
      val isConnected = Array.fill(nbrOfClients)(false)
      val isSignedIn = Array.fill(nbrOfClients)(false)

      def perform(i: Int, effects: Vector[Effect]): Unit = effects.foreach:
        case Effect.Connect       => isConnected(i) = true; give(i, Input.Opened)
        case Effect.Disconnect    => cut(i)
        case Effect.Send(message) => if isConnected(i) then toServer(i) :+= message
        case Effect.Sign(c)       => give(i, Input.Signed(c, PublicKey("k"), Signature("s")))
        case _                    => ()
      def give(i: Int, input: Input): Unit = perform(i, clients(i).receive(input))
      def cut(i: Int): Unit =
        toServer(i) = Vector.empty; toClient(i) = Vector.empty; isConnected(i) = false; isSignedIn(i) = false

      def serve(i: Int): Unit = for message <- toServer(i).headOption do
        toServer(i) = toServer(i).tail
        def answer(m: ToClient) = toClient(i) :+= m
        def read(found: Vector[Entry]) = answer(ToClient.Entries(family.id, found, log.lastNr))
        def change(event: Event) =
          val (longer, entry) = log.add(event)
          log = longer
          nbrOfChanges += 1
          for j <- 0 until nbrOfClients if isSignedIn(j) do toClient(j) :+= ToClient.Entries(family.id, Seq(entry), log.lastNr)
        message match
          case _: ToServer.Hello  => answer(ToClient.Welcome(1, challenge, canMail = true))
          case _: ToServer.SignIn =>
            isSignedIn(i) = true
            answer(ToClient.SignedIn(snallians(i).id, client, snallians, Seq.empty, Seq(family), Seq.empty))
          case ToServer.Snall(_, sendId, content) => log.findSnall(snallians(i).id, sendId) match
            case Some(entry) => read(Vector(entry))
            case None =>
              val (longer, entry) = log.add(Event.Snalled(snallians(i).id, Millis(0), sendId, content))
              log = longer
              for j <- 0 until nbrOfClients if isSignedIn(j) do
                toClient(j) :+= ToClient.Entries(family.id, Seq(entry), log.lastNr)
          case ToServer.EditSnall(_, nr, content) => change(Event.Edited(snallians(i).id, Millis(log.lastNr.value), nr, content))
          case ToServer.DeleteSnall(_, nr)        => change(Event.Deleted(snallians(i).id, Millis(log.lastNr.value), nr))
          case ToServer.ReadLatest(_, n)     => read(log.latest(n))
          case ToServer.ReadAfter(_, nr, n)  => read(log.after(nr, n.min(3))) // small pages, to get many of them
          case ToServer.ReadBefore(_, nr, n) => read(log.before(nr, n))
          case other                         => fail(s"unexpected: $other")

      def deliver(i: Int): Unit = for message <- toClient(i).headOption do
        toClient(i) = toClient(i).tail
        give(i, Input.Received(message))

      def tick(ms: Long): Unit = for i <- 0 until nbrOfClients do
        clients(i).now += ms
        give(i, Input.Tick)

      for i <- 0 until nbrOfClients do give(i, Input.Started(Some(saved), None))
      var nbrOfWritten = 0
      for _ <- 1 to 400 do
        val i = random.nextInt(nbrOfClients)
        random.nextInt(21) match
          case 0         => cut(i); give(i, Input.Closed)
          case 1         => cut(i) // without telling the client
          case 2         => give(i, Input.WokeUp)
          case 3 | 4     => tick(random.nextInt(5000))
          case 5 | 6 | 7 =>
            nbrOfWritten += 1
            give(i, Input.Write(family.id, SendId(s"$nbrOfWritten"), s"text $nbrOfWritten"))
          case 20 =>
            val snalls = clients(i).state.history(family.id).entries.filter(!_.event.isChange).map(_.nr)
            if snalls.nonEmpty then
              val nr = snalls(random.nextInt(snalls.size))
              give(i, if random.nextInt(4) == 0 then Input.Delete(family.id, nr) else Input.Edit(family.id, nr, s"changed ${random.nextInt(1000)}"))
          case n if n < 14 => serve(i)
          case _           => deliver(i)
      // The network works again. Long enough for the longest wait between two attempts.
      for _ <- 1 to 200 do
        tick(1000)
        for _ <- 1 to 30; i <- 0 until nbrOfClients do { serve(i); deliver(i) }
      assertEquals(log.entries.size, nbrOfWritten + nbrOfChanges, s"seed $seed")
      for f <- clients do
        assertEquals(f.state.outbox, Vector.empty, s"seed $seed")
        val got = f.state.history(family.id).entries
        assertEquals(got, log.entries.takeRight(got.size), s"seed $seed")
        assert(got.nonEmpty, s"seed $seed")
