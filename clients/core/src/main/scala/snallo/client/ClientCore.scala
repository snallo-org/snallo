package snallo.client

import language.experimental.safe
import snallo.*

/** What a client can be told: by the user, by the server, by the clock or by the place where it runs. */
enum Input:
  /** @param saved what is saved on the client, if it has a key
    * @param code   from the link that was opened, if any
    * @param unsent snalls that were written the last time, and were never confirmed
    */
  case Started(saved: Option[SavedAccess], code: Option[InviteCode], unsent: Vector[Outgoing] = Vector.empty)
  case Join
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
  case Write(channel: ChannelId, sendId: SendId, text: String)
  case Discard(sendId: SendId)
  case ReadEarlier(channel: ChannelId)
  case Invite(name: String)
  case InviteClient(snallian: SnallianId)
  case CloseInvitation
  case CloseNotice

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
    case Input.Started(saved, code, unsent) => started(state.copy(outbox = unsent), saved, code, now)

    case Input.Join => state.access match
      case Invited(code) => (state, Vector(CreateKey(code)))
      case _             => (state, Vector.empty)

    // What was not sent before can have been written by someone else, as another Snallian.
    case Input.KeySaved(code) => connect(state.copy(access = Joining(code), outbox = Vector.empty), now)
    case Input.KeyNotSaved    => (state.copy(access = CannotSaveKey), Vector.empty)

    case Input.CannotSign => notSignedIn(state, Reason.BadSignature, now)

    case Input.Opened =>
      if state.link != Connecting then (state, Vector.empty)
      else ask(state.copy(link = WaitingForWelcome, waitingSince = None), now, ToServer.Hello(Protocol.Version))

    case Input.Closed => (offline(state, now), Vector.empty)

    case Input.Received(message) =>
      received(state.copy(waitingSince = None, heardAt = now), message, now)

    case Input.Signed(challenge, key, signature) =>
      (state.link, state.access) match
        case (SigningIn(`challenge`), Joining(code))     => ask(state, now, ToServer.AcceptInvite(code, key, signature))
        case (SigningIn(`challenge`), Joined(client, _)) => ask(state, now, ToServer.SignIn(client, signature))
        case _                                           => (state, Vector.empty) // the connection was lost meanwhile

    case Input.Tick   => tick(state, now)
    case Input.WokeUp => wokeUp(state, now)

    case Input.Write(channel, sendId, text) =>
      val outgoing = Outgoing(channel, sendId, Content.Plain(text))
      if !Validate.isContentOk(outgoing.content) then (state, Vector.empty)
      else
        val next = state.copy(outbox = state.outbox :+ outgoing)
        if state.isOnline then ask(next, now, snall(outgoing)) else (next, Vector.empty)

    case Input.Discard(sendId) =>
      (state.copy(outbox = state.outbox.filterNot(o => o.sendId == sendId && o.problem.isDefined)), Vector.empty)

    case Input.ReadEarlier(channel) => state.history(channel).firstNr match
      case Some(nr) if state.isOnline => ask(state, now, ToServer.ReadBefore(channel, nr, PageSize))
      case _                          => (state, Vector.empty)

    case Input.Invite(name)         => askForInvitation(state, now, ToServer.Invite(name))
    case Input.InviteClient(snallian) => askForInvitation(state, now, ToServer.InviteClient(snallian))
    case Input.CloseInvitation      => (state.copy(invitation = None), Vector.empty)
    case Input.CloseNotice          => (state.copy(notice = None), Vector.empty)

  private def started(state: ClientState, saved: Option[SavedAccess], code: Option[InviteCode], now: Long): Result =
    (saved, code) match
      case (Some(SavedAccess(old, Some(client))), _) =>
        connect(state.copy(access = Joined(client, unusedCode = code.filter(_ != old))), now)
      // The answer never came the last time. The client may have joined, so it has to use the same key again.
      case (Some(SavedAccess(old, None)), _) if code.forall(_ == old) => connect(state.copy(access = Joining(old)), now)
      case (_, Some(code)) => (state.copy(access = Invited(code)), Vector.empty)
      case _               => (state.copy(access = NoInvitation), Vector.empty)

  private def connect(state: ClientState, now: Long): Result =
    (state.copy(link = Connecting, waitingSince = Some(now)), Vector(Connect))

  /** Send something that the server will answer. */
  private def ask(state: ClientState, now: Long, messages: ToServer*): Result =
    val next = if messages.isEmpty then state else state.copy(waitingSince = state.waitingSince.orElse(Some(now)))
    (next, messages.toVector.map(Send(_)))

  /** It is not asked for again if the connection is lost, since the server may already have created it. */
  private def askForInvitation(state: ClientState, now: Long, message: ToServer): Result =
    if state.isOnline && !state.isInviting then ask(state.copy(isInviting = true), now, message) else (state, Vector.empty)

  /** The connection is lost. The client tries again after a while, and waits longer for each time that it fails. */
  private def offline(state: ClientState, now: Long): ClientState =
    val isWelcome = state.access match
      case _: (Joining | Joined) => true
      case _                     => false
    val delay = (1000L << state.nbrOfFailedAttempts.min(5)).min(MaxRetryDelay)
    state.copy(
      link = Offline(retryAt = Option.when(isWelcome)(now + delay)),
      nbrOfFailedAttempts = state.nbrOfFailedAttempts + 1,
      waitingSince = None,
      isInviting = false,
      notice = if state.isInviting then Some(Notice.NoAnswer) else state.notice,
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
    ask(state, now, state.channels.map(c => question(c.id, state.history(c.id)))*)

  private def question(channel: ChannelId, history: History): ToServer = history.lastNr match
    case Some(nr) => ToServer.ReadAfter(channel, nr, PageSize)
    case None     => ToServer.ReadLatest(channel, PageSize)

  private def snall(outgoing: Outgoing): ToServer = ToServer.Snall(outgoing.channel, outgoing.sendId, outgoing.content)

  private def received(state: ClientState, message: ToClient, now: Long): Result = message match
    case ToClient.Welcome(_, challenge) =>
      if state.link != WaitingForWelcome then (state, Vector.empty)
      else (state.copy(link = SigningIn(challenge), waitingSince = Some(now)), Vector(Sign(challenge)))

    case in: ToClient.SignedIn => signedIn(state, in, now)

    case ToClient.SnallianJoined(snallian) =>
      (state.copy(snallians = state.snallians.filterNot(_.id == snallian.id) :+ snallian), Vector.empty)

    case ToClient.Invited(name, code) => (state.copy(invitation = Some(Invitation(name, code)), isInviting = false), Vector.empty)

    case ToClient.Entries(channel, entries, lastNr) => gotEntries(state, channel, entries.toVector, lastNr, now)

    case ToClient.Failed(reason, Some(sendId)) =>
      val outbox = state.outbox.map(o => if o.sendId == sendId then o.copy(problem = Some(reason)) else o)
      (state.copy(outbox = outbox), Vector.empty)

    case ToClient.Failed(reason, None) =>
      if state.isOnline then (state.copy(notice = Some(Notice.NotDone(reason)), isInviting = false), Vector.empty)
      else notSignedIn(state, reason, now)

  private def notSignedIn(state: ClientState, reason: Reason, now: Long): Result =
    val access = (reason, state.access) match
      // The key of this client is of no use, for example since the server has started from the beginning again.
      case (Reason.UnknownClient | Reason.BadSignature, Joined(_, Some(code))) => Some(Invited(code))
      case (Reason.UnknownClient | Reason.BadSignature | Reason.BadInvite | Reason.WrongVersion, _) => Some(Refused(reason))
      case _ => None // try again
    disconnect(state.copy(access = access.getOrElse(state.access)), now)

  private def signedIn(state: ClientState, in: ToClient.SignedIn, now: Long): Result =
    val notice = state.access match
      case Joined(_, Some(_)) => Some(Notice.LinkNotUsed)
      case _                  => state.notice
    val save = state.access match
      case Joined(in.client, _) => Vector.empty
      case _                    => Vector(SaveClient(in.client))
    val ids = in.channels.map(_.id).toSet
    val next = state.copy(
      access = Joined(in.client),
      link = Online,
      me = Some(in.snallian),
      snallians = in.snallians.toVector,
      channels = in.channels.toVector,
      histories = state.histories.filter((id, _) => ids(id)),
      notice = notice,
    )
    val (asked, questions) = askForNews(next, now)
    val (last, snalls) = ask(asked, now, next.outbox.filter(_.problem.isEmpty).map(snall)*)
    (last, save ++ Vector(ForgetLink) ++ questions ++ snalls)

  private def gotEntries(state: ClientState, channel: ChannelId, entries: Vector[Entry], lastNr: EntryNr, now: Long): Result =
    val confirmed = entries.map(_.event).collect { case Event.Snalled(by, _, sendId, _) if state.me.contains(by) => sendId }.toSet
    val next = state.copy(
      outbox = state.outbox.filterNot(o => o.channel == channel && confirmed(o.sendId)),
      nbrOfFailedAttempts = 0, // not already when signing in, since the network may be too slow for what comes after it
    )
    val old = next.history(channel)
    def withHistory(h: History): ClientState = next.copy(histories = next.histories + (channel -> h))
    if old.lastNr.exists(_.value > lastNr.value) then
      // The server has less than before, for example since a backup has been restored. Start again from what it has.
      ask(withHistory(History()), now, ToServer.ReadLatest(channel, PageSize))
    else
      // If there is a gap, these entries are left out. They come again as an answer to the question below.
      val history = old.joinedWith(entries).getOrElse(old)
      history.lastNr match
        case Some(nr) if nr.value < lastNr.value && !history.askedAfter.contains(nr) =>
          val asked = withHistory(history.copy(askedAfter = Some(nr)))
          ask(asked, now, ToServer.ReadAfter(channel, nr, PageSize))
        case _ => (withHistory(history), Vector.empty)
