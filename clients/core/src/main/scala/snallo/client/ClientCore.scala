package snallo.client

import language.experimental.safe
import snallo.*

/** What a client can be told: by the user, by the server, by the clock or by the place where it runs. */
enum Input:
  /** @param saved what is saved on the client, if it has a key
    * @param code   from the link that was opened, if any
    * @param place  from the address of the page, if any
    * @param unsent snalls that were written the last time, and were never confirmed
    */
  case Started(saved: Option[SavedAccess], code: Option[InviteCode], place: Option[Path] = None, unsent: Vector[Outgoing] = Vector.empty,
    nbrOfKnownClients: Option[Int] = None)
  /** @param profile is needed by someone who is new to snallo */
  case Join(profile: Option[Profile])
  case CheckUserId(userId: UserId)
  case KeySaved(code: InviteCode)
  case KeyNotSaved
  /** The key of this client does not work any more. */
  case CannotSign
  case Opened
  case Closed
  case Received(message: ToClient)
  case Signed(challenge: Challenge, key: PublicKey, signature: Signature)
  /** Comes about once a second. */
  case Tick
  /** The screen has been turned on, or the network is back. */
  case WokeUp
  case Write(leaf: LeafId, sendId: SendId, text: String)
  case Discard(sendId: SendId)
  /** Change what one of one's own snalls says. */
  case Edit(leaf: LeafId, snall: EntryNr, text: String)
  case Delete(leaf: LeafId, snall: EntryNr)
  case ReadEarlier(leaf: LeafId)
  /** The user has seen everything in the leaf, up to and including this entry. */
  case Seen(leaf: LeafId, nr: EntryNr)
  /** Go to a place in the tree, or to one's own channel. */
  case GoTo(place: Option[Path])
  /** Create a channel in one of one's own branches. */
  case CreateChannel(path: Path)
  /** Give a channel another name in the same branch. */
  case Rename(leaf: LeafId, name: String)
  /** Go to the channel for direct messages with someone, or ask for one. */
  case GoDirect(snallian: SnallianId)
  case AnswerDirect(snallian: SnallianId, isYes: Boolean)
  case CloseDirect(leaf: LeafId)
  case OpenDirect(leaf: LeafId)
  case AcceptOffer
  case DeclineOffer
  case Invite(leaf: LeafId, name: String)
  case InviteGroup(leaf: LeafId, maxNbrOfPeople: Int)
  /** Show the link for a group again. */
  case ShowGroupInvite(leaf: LeafId)
  case CloseGroupInvite(leaf: LeafId)
  case InviteClient(snallian: SnallianId)
  case CloseInvitation
  case CloseNotice
  /** Send a code to this address, to see if it belongs to the user. */
  case SetMail(address: String, language: String)
  case ConfirmMail(code: String)
  /** The user does not want to confirm the address, or wants to write another. */
  case ForgetMailCode
  case RemoveMail
  /** The user has lost all clients, and wants a link by mail. */
  case AskForWayBack(address: String, language: String)

/** What a client saves together with its key. Its id is known when the server has accepted the key. */
case class SavedAccess(code: InviteCode, client: Option[ClientId])

/** What the client has to do, in this order. */
enum Effect:
  case Connect
  case Disconnect
  case Send(message: ToServer)
  case Sign(challenge: Challenge)
  /** Create a key and save it together with the code, and then give the input KeySaved or KeyNotSaved. */
  case CreateKey(code: InviteCode)
  case SaveClient(client: ClientId)
  /** Remove the code of the invitation from the address bar. */
  case ForgetLink
  /** The server has another build of snallo than this client, so load the client again when it does not disturb the user.
    * @param build that of the server, if it is known
    */
  case LoadAgain(build: Option[String])

/** The rules of a client, without network, clock and screen: a state and an input give a new state and some effects. */
object ClientCore:
  import Access.*, Effect.*, Link.*

  type Result = (ClientState, Vector[Effect])

  /** How many entries to ask for at first, and when the user wants to see earlier ones. */
  val PageSize = 50

  /** If the server has not answered after this long, the connection is considered lost. After failed attempts the client
    * is more patient, since the network may be slow.
    */
  val AnswerTimeout = 8_000L

  /** If nothing has been heard for this long, the client asks if there is anything new. */
  val QuietTime = 45_000L

  /** The server disconnects a client it has not heard from for this long, so there is no point in asking. */
  val DeadTime = 75_000L

  val MaxRetryDelay = 30_000L

  /** An attempt to connect that is older than this is started over when the computer or phone wakes up. */
  val FreshTime = 2_000L

  /** @param now milliseconds, according to the clock where the client runs */
  def receive(state: ClientState, input: Input, now: Long): Result = input match
    case Input.Started(saved, code, place, unsent, nbrOfKnownClients) =>
      started(state.copy(outbox = unsent, nbrOfKnownClients = nbrOfKnownClients.orElse(state.nbrOfKnownClients), place = place.orElse(state.place)), saved, code, now)

    case Input.Join(profile) => state.access match
      case Invited(code, invite) =>
        val invitedTo = invite.collect { case InviteInfo.ForPerson(_, Some(path)) => path }
        (state.copy(profile = profile, awaited = invitedTo), Vector(CreateKey(code)))
      case _ => (state, Vector.empty)

    case Input.CheckUserId(userId) => askAboutUserId(state.copy(askedUserId = Some(userId)), now)

    // What was not sent before can have been written by someone else, as another Snallian.
    case Input.KeySaved(code) =>
      val next = state.copy(access = Joining(code), outbox = Vector.empty)
      state.link match
        case SigningIn(challenge) => (next.copy(waitingSince = Some(now)), Vector(Sign(challenge)))
        case Offline(_) | Online  => connect(next, now)
        case _                    => (next, Vector.empty) // it goes on when the challenge comes
    case Input.KeyNotSaved => (state.copy(access = CannotSaveKey), Vector.empty)

    case Input.CannotSign => notSignedIn(state, Reason.BadSignature, now)

    case Input.Opened =>
      if state.link != Connecting then (state, Vector.empty)
      else ask(state.copy(link = WaitingForWelcome, waitingSince = None), now, ToServer.Hello(Protocol.Version))

    case Input.Closed => (offline(state, now), Vector.empty)

    case Input.Received(message) =>
      received(state.copy(waitingSince = None, heardAt = now), message, now)

    case Input.Signed(challenge, key, signature) =>
      (state.link, state.access) match
        case (SigningIn(`challenge`), Joining(code))     => ask(state, now, ToServer.AcceptInvite(code, key, signature, state.profile))
        case (SigningIn(`challenge`), Joined(client, _)) => ask(state, now, ToServer.SignIn(client, signature))
        case _                                           => (state, Vector.empty) // the connection was lost meanwhile

    case Input.Tick   => tick(state, now)
    case Input.WokeUp => wokeUp(state, now)

    case Input.Write(leaf, sendId, text) =>
      val outgoing = Outgoing(leaf, sendId, Content.Plain(text))
      if !Validate.isContentOk(outgoing.content) then (state, Vector.empty)
      else
        val next = state.copy(outbox = state.outbox :+ outgoing)
        if state.isOnline then ask(next, now, snall(outgoing)) else (next, Vector.empty)

    case Input.Discard(sendId) =>
      (state.copy(outbox = state.outbox.filterNot(o => o.sendId == sendId && o.problem.isDefined)), Vector.empty)

    case Input.ReadEarlier(leaf) => state.history(leaf).firstNr match
      case Some(nr) if state.isOnline => ask(state, now, ToServer.ReadBefore(leaf, nr, PageSize))
      case _                          => (state, Vector.empty)

    // If the client is offline, the server is told when it is back.
    case Input.Seen(leaf, nr) if nr.value > state.bookmark(leaf).value =>
      val next = state.copy(bookmarks = state.bookmarks + (leaf -> nr))
      if state.isOnline then ask(next, now, ToServer.MarkRead(leaf, nr)) else (next, Vector.empty)
    case _: Input.Seen => (state, Vector.empty)

    case Input.Edit(leaf, snall, text) =>
      val content = Content.Plain(text)
      if state.isOnline && Validate.isContentOk(content) then ask(state, now, ToServer.EditSnall(leaf, snall, content))
      else (state, Vector.empty)
    case Input.Delete(leaf, snall) =>
      if state.isOnline then ask(state, now, ToServer.DeleteSnall(leaf, snall)) else (state, Vector.empty)

    case Input.GoTo(place) => (state.copy(place = place), Vector.empty)

    case Input.CreateChannel(path) =>
      if state.leaves.exists(_.path == path) then (state.copy(place = Some(path)), Vector.empty)
      else if state.isOnline then ask(state.copy(awaited = Some(path)), now, ToServer.CreateLeaf(path, LeafType.Channel))
      else (state, Vector.empty)

    case Input.Rename(leaf, name) =>
      if state.isOnline then ask(state, now, ToServer.RenameLeaf(leaf, name)) else (state, Vector.empty)

    case Input.GoDirect(other) => state.direct(other) match
      case Direct.Linked(path)                   => (state.copy(place = Some(path)), Vector.empty)
      case Direct.WaitsForMe                     => answerDirect(state, now, other, isYes = true)
      case Direct.NotAsked if state.isOnline     => ask(state, now, ToServer.AskDirect(other))
      case Direct.NotAsked | Direct.WaitsForOther => (state, Vector.empty)
    case Input.AnswerDirect(other, isYes) => answerDirect(state, now, other, isYes)
    case Input.CloseDirect(leaf) if state.isOnline => ask(state, now, ToServer.CloseDirect(leaf))
    case Input.OpenDirect(leaf) if state.isOnline  => ask(state, now, ToServer.OpenDirect(leaf))
    case Input.CloseDirect(_) | Input.OpenDirect(_) => (state, Vector.empty)

    case Input.AcceptOffer => state.offer match
      case Some(offer) if state.isOnline =>
        ask(state.copy(offer = None, awaited = Some(offer.path)), now, ToServer.JoinLeaf(offer.code))
      case _ => (state, Vector.empty)
    case Input.DeclineOffer => (state.copy(offer = None), Vector.empty)

    case Input.Invite(leaf, name)     => askForInvitation(state, now, Invitee.Person(name), ToServer.Invite(leaf, name))
    case Input.InviteClient(snallian) => askForInvitation(state, now, Invitee.OwnClient, ToServer.InviteClient(snallian))
    case Input.InviteGroup(leaf, max) => askForInvitation(state, now, Invitee.Group(max), ToServer.InviteGroup(leaf, max))
    case Input.ShowGroupInvite(leaf) =>
      val shown = state.groupInvites.get(leaf).map(g => Invitation(Invitee.Group(g.maxNbrOfPeople), g.code))
      (state.copy(invitation = shown), Vector.empty)
    case Input.CloseGroupInvite(leaf) =>
      if state.isOnline then ask(state, now, ToServer.CloseGroupInvite(leaf)) else (state, Vector.empty)
    case Input.CloseInvitation        => (state.copy(invitation = None), Vector.empty)
    case Input.CloseNotice            => (state.copy(notice = None), Vector.empty)

    case Input.SetMail(address, language) =>
      if state.isOnline && Validate.isMailAddress(address) then ask(state.copy(mailProblem = None), now, ToServer.SetMail(address, language))
      else (state, Vector.empty)
    case Input.ConfirmMail(code) =>
      if state.isOnline then ask(state.copy(mailProblem = None), now, ToServer.ConfirmMail(code)) else (state, Vector.empty)
    case Input.ForgetMailCode => (state.copy(mailToConfirm = None, mailProblem = None), Vector.empty)
    case Input.RemoveMail => state.mail match
      case Some(address) if state.isOnline => ask(state, now, ToServer.RemoveMail(address))
      case _                               => (state, Vector.empty)

    case Input.AskForWayBack(address, language) =>
      if state.isOutside && !state.isAskingForWayBack && Validate.isMailAddress(address) then
        connect(state.copy(wayBack = Some(WayBack.Asking(address, language)), nbrOfFailedAttempts = 0), now)
      else (state, Vector.empty)

  /** Someone who says yes comes to the channel at once. */
  private def answerDirect(state: ClientState, now: Long, other: SnallianId, isYes: Boolean): Result =
    if !state.isOnline then (state, Vector.empty)
    else
      val path = for self <- state.self; them <- state.snallian(other) if isYes yield Tree.direct(self.userId, them.userId)
      ask(state.copy(awaited = path.orElse(state.awaited)), now, ToServer.AnswerDirect(other, isYes))

  private def started(state: ClientState, saved: Option[SavedAccess], code: Option[InviteCode], now: Long): Result =
    (saved, code) match
      case (Some(SavedAccess(old, Some(client))), _) =>
        connect(state.copy(access = Joined(client, unusedCode = code.filter(_ != old))), now)
      // The answer never came the last time. The client may have joined, so it has to use the same key again.
      case (Some(SavedAccess(old, None)), _) if code.forall(_ == old) => connect(state.copy(access = Joining(old)), now)
      case (_, Some(code)) => connect(state.copy(access = Invited(code)), now)
      case _               => (state.copy(access = NoInvitation), Vector.empty)

  private def connect(state: ClientState, now: Long): Result =
    (state.copy(link = Connecting, waitingSince = Some(now)), Vector(Connect))

  /** Send something that the server will answer. */
  private def ask(state: ClientState, now: Long, messages: ToServer*): Result =
    val next = if messages.isEmpty then state else state.copy(waitingSince = state.waitingSince.orElse(Some(now)))
    (next, messages.toVector.map(Send(_)))

  private def askAboutUserId(state: ClientState, now: Long): Result = (state.link, state.access, state.askedUserId) match
    case (_: SigningIn, Invited(code, Some(_)), Some(userId)) => ask(state, now, ToServer.CheckUserId(code, userId))
    case _ => (state, Vector.empty) // it is asked when the server has told what the invitation is for

  /** It is not asked for again if the connection is lost, since the server may already have created it. */
  private def askForInvitation(state: ClientState, now: Long, invitee: Invitee, message: ToServer): Result =
    if state.canAskForInvitation then ask(state.copy(inviting = Some(invitee)), now, message) else (state, Vector.empty)

  /** The connection is lost. The client tries again after a while, and waits longer for each time that it fails. */
  private def offline(state: ClientState, now: Long): ClientState =
    val isWelcome = state.access match
      case _: (Invited | Joining | Joined) => true
      case _                               => state.isAskingForWayBack
    val delay = (1000L << state.nbrOfFailedAttempts.min(5)).min(MaxRetryDelay)
    state.copy(
      link = Offline(retryAt = Option.when(isWelcome)(now + delay)),
      nbrOfFailedAttempts = state.nbrOfFailedAttempts + 1,
      waitingSince = None,
      inviting = None,
      notice = if state.inviting.isDefined then Some(Notice.NoAnswer) else state.notice,
      histories = state.histories.map((id, h) => id -> h.copy(askedAfter = None)),
    )

  private def disconnect(state: ClientState, now: Long): Result = (offline(state, now), Vector(Disconnect))

  private def patience(state: ClientState): Long = AnswerTimeout * (1 + state.nbrOfFailedAttempts.min(3))

  private def tick(state: ClientState, now: Long): Result = state.link match
    case Offline(Some(retryAt)) if now >= retryAt                    => connect(state, now)
    case Offline(_)                                                  => (state, Vector.empty)
    case _ if state.waitingSince.exists(now - _ > patience(state)) => disconnect(state, now)
    case Online if state.waitingSince.isEmpty && now - state.heardAt > QuietTime => askForNews(state, now)
    case _                                                           => (state, Vector.empty)

  private def wokeUp(state: ClientState, now: Long): Result =
    def startOver(): Result =
      val (lost, effects) = disconnect(state, now)
      val (next, more) = connect(lost.copy(nbrOfFailedAttempts = 0), now)
      (next, effects ++ more)
    state.link match
      case Offline(None)    => (state, Vector.empty)
      case Offline(Some(_)) => connect(state.copy(nbrOfFailedAttempts = 0), now)
      case Online           => if now - state.heardAt > DeadTime then startOver() else askForNews(state, now)
      case _                => if state.waitingSince.exists(now - _ > FreshTime) then startOver() else (state, Vector.empty)

  /** The answer also shows that the connection works, which a web browser cannot tell by itself. */
  private def askForNews(state: ClientState, now: Long): Result =
    ask(state, now, state.leaves.map(l => question(l.id, state.history(l.id)))*)

  private def question(leaf: LeafId, history: History): ToServer = history.lastNr match
    case Some(nr) => ToServer.ReadAfter(leaf, nr, PageSize)
    case None     => ToServer.ReadLatest(leaf, PageSize)

  private def snall(outgoing: Outgoing): ToServer = ToServer.Snall(outgoing.leaf, outgoing.sendId, outgoing.content)

  private def welcomed(state: ClientState, challenge: Challenge, canMail: Boolean, now: Long): Result =
    val next = state.copy(link = SigningIn(challenge), canMail = canMail)
    if state.link != WaitingForWelcome then (state, Vector.empty)
    else if state.isOutside then askForWayBack(next, now)
    else state.access match
      case Invited(code, _) => ask(next, now, ToServer.LookAtInvite(code))
      case _                => (next.copy(waitingSince = Some(now)), Vector(Sign(challenge)))

  private def received(state: ClientState, message: ToClient, now: Long): Result = message match
    case ToClient.Welcome(_, challenge, canMail, build, purgeAfterDays) =>
      val (next, effects) = welcomed(state.copy(purgeAfterDays = purgeAfterDays), challenge, canMail, now)
      (next, effects ++ Option.when(build.nonEmpty && build != Build.Id)(LoadAgain(Some(build))))

    case ToClient.InviteFound(code, invite) => inviteFound(state, code, invite, now)

    case ToClient.UserIdChecked(userId, suggestion) =>
      (state.copy(checkedUserId = Some(CheckedUserId(userId, suggestion))), Vector.empty)

    case in: ToClient.SignedIn => signedIn(state, in, now)

    case ToClient.MailLinkAsked(address) => disconnect(state.copy(wayBack = Some(WayBack.Asked(address))), now)

    case ToClient.OwnClients(nbrOfClients, latest) =>
      val isNew = state.nbrOfKnownClients.exists(_ < nbrOfClients)
      val next = state.copy(ownClients = Some(OwnClients(nbrOfClients, latest)), nbrOfKnownClients = Some(nbrOfClients))
      (if isNew then next.copy(notice = Some(Notice.NewClient)) else next, Vector.empty)

    case ToClient.MailCodeSent(address) => (state.copy(mailToConfirm = Some(address)), Vector.empty)
    case ToClient.MailChanged(address) =>
      (state.copy(mail = address, mailToConfirm = None, mailProblem = None), Vector.empty)

    case ToClient.Introduced(snallians) =>
      val ids = snallians.map(_.id).toSet
      (state.copy(snallians = state.snallians.filterNot(s => ids(s.id)) ++ snallians), Vector.empty)

    case ToClient.LeafChanged(leaf) =>
      val isNew = !state.leaves.exists(_.id == leaf.id)
      val isAwaited = state.awaited.exists(leaf.hasBeenAt)
      val next = state.copy(
        leaves = state.leaves.filterNot(_.id == leaf.id) :+ leaf,
        place = if isAwaited then Some(leaf.path) else state.place,
        awaited = if isAwaited then None else state.awaited,
      )
      if isNew then ask(next, now, question(leaf.id, History())) else (next, Vector.empty)

    case ToClient.DirectQuestions(toMe, fromMe) =>
      (state.copy(directToMe = toMe.toVector, directFromMe = fromMe.toVector), Vector.empty)

    case ToClient.Invited(_, code) => (state.copy(invitation = state.inviting.map(Invitation(_, code)), inviting = None), Vector.empty)

    case ToClient.GroupInviteChanged(leaf, invite) =>
      (state.copy(groupInvites = invite.fold(state.groupInvites - leaf)(i => state.groupInvites + (leaf -> i))), Vector.empty)

    case ToClient.Entries(leaf, entries, lastNr) => gotEntries(state, leaf, entries.toVector, lastNr, now)

    case ToClient.MarkedRead(leaf, nr) =>
      val furthest = EntryNr(nr.value.max(state.bookmark(leaf).value))
      (state.copy(bookmarks = state.bookmarks + (leaf -> furthest)), Vector.empty)

    case ToClient.Failed(reason, Some(sendId)) =>
      val outbox = state.outbox.map(o => if o.sendId == sendId then o.copy(problem = Some(reason)) else o)
      (state.copy(outbox = outbox), Vector.empty)

    case ToClient.Failed(reason @ (Reason.BadMailCode | Reason.TooManyMails), None) =>
      (state.copy(mailProblem = Some(reason)), Vector.empty)

    case ToClient.Failed(_, None) if state.isAskingForWayBack => disconnect(state.copy(wayBack = Some(WayBack.Impossible)), now)

    case ToClient.Failed(reason, None) =>
      if !state.isOnline then notSignedIn(state, reason, now)
      else
        val told = state.copy(notice = Some(Notice.NotDone(reason)), inviting = None, awaited = None)
        state.access match
          case Joined(client, Some(_)) if reason == Reason.BadInvite => (told.copy(access = Joined(client)), Vector(ForgetLink))
          case _                                                     => (told, Vector.empty)

  private def askForWayBack(state: ClientState, now: Long): Result = state.wayBack match
    case Some(WayBack.Asking(address, language)) if state.canMail => ask(state, now, ToServer.AskForMailLink(address, language))
    case Some(_: WayBack.Asking) => disconnect(state.copy(wayBack = Some(WayBack.Impossible)), now)
    case _                       => disconnect(state, now)

  private def inviteFound(state: ClientState, code: InviteCode, invite: InviteInfo, now: Long): Result = state.access match
    case Invited(`code`, _) => askAboutUserId(state.copy(access = Invited(code, Some(invite))), now)
    case Joined(client, Some(`code`)) =>
      val next = state.copy(access = Joined(client))
      val shown = invite match
        case InviteInfo.ForPerson(_, Some(path)) if state.leaves.exists(_.path == path) => next.copy(place = Some(path))
        case InviteInfo.ForPerson(by, Some(path)) => next.copy(offer = Some(Offer(code, by, path)))
        case _                                       => next.copy(notice = Some(Notice.LinkNotUsed))
      (shown, Vector(ForgetLink))
    case _ => (state, Vector.empty)

  private def notSignedIn(state: ClientState, reason: Reason, now: Long): Result = (reason, state.access) match
    // Someone else was quicker, or the page has been loaded again and has forgotten what was chosen.
    case (Reason.BadUserId, Joining(code)) =>
      val (lost, effects) = disconnect(state.copy(access = Invited(code)), now)
      val (next, more) = connect(lost, now)
      (next, effects ++ more)
    case _ => refused(state, reason, now)

  private def refused(state: ClientState, reason: Reason, now: Long): Result =
    val access = (reason, state.access) match
      // The key of this client is of no use, for example since the server has started from the beginning again.
      case (Reason.UnknownClient | Reason.BadSignature, Joined(_, Some(code))) => Some(Invited(code))
      case (Reason.UnknownClient | Reason.BadSignature | Reason.BadInvite | Reason.WrongVersion, _) => Some(Refused(reason))
      case _ => None // try again
    val (next, effects) = disconnect(state.copy(access = access.getOrElse(state.access)), now)
    (next, effects ++ Option.when(reason == Reason.WrongVersion)(LoadAgain(None)))

  private def signedIn(state: ClientState, in: ToClient.SignedIn, now: Long): Result =
    val unusedCode = state.access match
      case Joined(_, code) => code
      case _               => None
    // The connection may have been lost after the leaf was created or joined, but before the client was told.
    val found = state.awaited.filter(path => in.leaves.exists(_.hasBeenAt(path)))
    val save = state.access match
      case Joined(in.client, _) => Vector.empty
      case _                    => Vector(SaveClient(in.client))
    val ids = in.leaves.map(_.id).toSet
    val known = in.bookmarks.map(b => b.leaf -> b.nr).toMap
    val readOffline = in.leaves.toVector.map(l => Bookmark(l.id, state.bookmark(l.id)))
      .filter(b => b.nr.value > known.get(b.leaf).fold(0L)(_.value))
    val next = state.copy(
      access = Joined(in.client, unusedCode),
      link = Online,
      me = Some(in.snallian),
      snallians = in.snallians.toVector,
      branches = in.branches.toVector,
      leaves = in.leaves.toVector,
      groupInvites = Map.empty, // they come after this message
      directToMe = Vector.empty,
      directFromMe = Vector.empty,
      mail = None,              // so does this, if there is one
      nbrOfKnownClients = if save.isEmpty then state.nbrOfKnownClients else None, // it may have been about someone else
      histories = state.histories.filter((id, _) => ids(id)),
      bookmarks = known ++ readOffline.map(b => b.leaf -> b.nr),
      place = found.orElse(state.place),
      awaited = None,
      notice = if state.awaited.isDefined && found.isEmpty then Some(Notice.NoAnswer) else state.notice,
    )
    val (asked, questions) = askForNews(next, now)
    val (last, snalls) = ask(asked, now, (readOffline.map(b => ToServer.MarkRead(b.leaf, b.nr)) ++ next.outbox.filter(_.problem.isEmpty).map(snall))*)
    val aboutLink = unusedCode.fold(Vector(ForgetLink))(code => Vector(Send(ToServer.LookAtInvite(code))))
    (last, save ++ aboutLink ++ questions ++ snalls)

  private def gotEntries(state: ClientState, leaf: LeafId, entries: Vector[Entry], lastNr: EntryNr, now: Long): Result =
    val confirmed = entries.map(_.event).collect { case Event.Snalled(by, _, sendId, _, _) if state.me.contains(by) => sendId }.toSet
    val next = state.copy(
      outbox = state.outbox.filterNot(o => o.leaf == leaf && confirmed(o.sendId)),
      nbrOfFailedAttempts = 0, // not already when signing in, since the network may be too slow for what comes after it
    )
    val old = next.history(leaf)
    def withHistory(h: History): ClientState = next.copy(histories = next.histories + (leaf -> h))
    if old.lastNr.exists(_.value > lastNr.value) then
      // The server has less than before, for example since a backup has been restored. Start again from what it has.
      val bookmark = EntryNr(next.bookmark(leaf).value.min(lastNr.value))
      ask(withHistory(History()).copy(bookmarks = next.bookmarks + (leaf -> bookmark)), now, ToServer.ReadLatest(leaf, PageSize))
    else
      // If there is a gap, these entries are left out. They come again as an answer to the question below.
      val history = old.joinedWith(entries).getOrElse(old)
      history.lastNr match
        case Some(nr) if nr.value < lastNr.value && !history.askedAfter.contains(nr) =>
          val asked = withHistory(history.copy(askedAfter = Some(nr)))
          ask(asked, now, ToServer.ReadAfter(leaf, nr, PageSize))
        case _ => (withHistory(history), Vector.empty)
