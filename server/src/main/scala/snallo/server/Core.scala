package snallo.server

import language.experimental.safe
import snallo.*

/** Identifies a connection for as long as the server runs. */
case class ConnectionId(nr: Long)

/** What the server knows about a connection. It is signed in when `client` is defined.
  * @param hasInvite has shown an invitation that can be used
  */
case class Connection(challenge: Option[Challenge] = None, client: Option[Client] = None, hasInvite: Boolean = false):
  /** Someone with an invitation may need some time to choose a name. */
  def mayStay: Boolean = client.isDefined || hasInvite

/** What is saved when a Snallian has read further in a leaf. */
case class BookmarkMoved(snallian: SnallianId, leaf: LeafId, nr: EntryNr)

/** The mail address of a Snallian, which has been confirmed. It is written in small letters. Only the Snallian gets to know it. */
case class MailAddress(snallian: SnallianId, address: String)

/** A code has been sent to the address, to see if it belongs to the Snallian. */
case class UnconfirmedMail(address: String, code: String, until: Millis, attemptsLeft: Int)

case class State(
  registry: Registry = Registry(),
  logs: Map[LeafId, EventLog] = Map.empty, // one for each leaf in the registry
  bookmarks: Map[SnallianId, Map[LeafId, EntryNr]] = Map.empty,
  mails: Map[SnallianId, String] = Map.empty,
  connections: Map[ConnectionId, Connection] = Map.empty,
  unconfirmedMails: Map[SnallianId, UnconfirmedMail] = Map.empty,
  quota: MailQuota = MailQuota(),
):
  /** The last entry in the leaf that the Snallian has read. The first entry has number 1. */
  def bookmark(snallian: SnallianId, leaf: LeafId): EntryNr =
    bookmarks.get(snallian).flatMap(_.get(leaf)).getOrElse(EntryNr(0))

  def withBookmark(moved: BookmarkMoved): State =
    val ofSnallian = bookmarks.getOrElse(moved.snallian, Map.empty) + (moved.leaf -> moved.nr)
    copy(bookmarks = bookmarks + (moved.snallian -> ofSnallian))

/** What has to be done after a message, in this order. */
enum Effect:
  case SaveChange(change: Change)
  case SaveEntry(leaf: LeafId, entry: Entry)
  case SaveBookmark(moved: BookmarkMoved)
  /** All of them, instead of those that were saved before. */
  case SaveMails(mails: Seq[MailAddress])
  case Send(to: ConnectionId, message: ToClient)
  case Close(connection: ConnectionId)
  case SendMail(mail: Mail)
  /** Give this to `mailLinks` later, when the answer has been sent. The time it takes then tells nothing about if the address is known. */
  case MakeMailLinks(address: String, language: String)

/** What the core needs from the outside: time, randomness and cryptography. Tests can decide what they are. */
trait Env:
  def now(): Millis
  def newId(): String
  def newSecret(): String
  /** Random digits that a person can copy. */
  def newDigits(nbrOfDigits: Int): String
  def hash(code: InviteCode): String
  def isSigned(challenge: Challenge, key: PublicKey, signature: Signature): Boolean

/** The rules of the server, without network and files: a state and a message give a new state and some effects.
  * @param canMail if there is a mail server
  * @param purgeAfterDays only to tell the clients
  */
class Core(env: Env, canMail: Boolean = false, build: String = "", purgeAfterDays: Int = Protocol.PurgeAfterDays):
  import Effect.*, Reason.*

  type Result = (State, Vector[Effect])

  def opened(state: State, from: ConnectionId): State =
    state.copy(connections = state.connections + (from -> Connection()))

  def closed(state: State, from: ConnectionId): State =
    state.copy(connections = state.connections - from)

  /** The message is None if it could not be understood. */
  def receive(state: State, from: ConnectionId, message: Option[ToServer]): Result =
    state.connections.get(from) match
      case None => (state, Vector.empty) // it has just been closed
      case Some(connection) => (message, connection.client) match
        case (None, _)               => failed(state, from, BadMessage)
        case (Some(m), None)         => beforeSignIn(state, from, connection, m)
        case (Some(m), Some(client)) => afterSignIn(state, from, client.snallian, m)

  private def beforeSignIn(state: State, from: ConnectionId, connection: Connection, message: ToServer): Result =
    import ToServer.*
    // A challenge can only be used once, whether the attempt succeeds or not.
    val used = withConnection(state, from, connection.copy(challenge = None))
    (message, connection.challenge) match
      case (Hello(Protocol.Version), _) =>
        val challenge = Challenge(env.newSecret())
        val next = withConnection(state, from, connection.copy(challenge = Some(challenge)))
        (next, Vector(Send(from, ToClient.Welcome(Protocol.Version, challenge, canMail, build, purgeAfterDays))))

      case (Hello(_), _) =>
        val (next, effects) = failed(state, from, WrongVersion)
        (next, effects :+ Close(from))

      case (LookAtInvite(code), Some(_)) =>
        val (next, effects) = lookAtInvite(state, from, code)
        (withConnection(next, from, connection.copy(hasInvite = connection.hasInvite || openInvite(state, code).isDefined)), effects)

      // Only for those who have an invitation, so that strangers cannot find out who is here.
      case (CheckUserId(code, userId), Some(_)) =>
        orFailed(state, from):
          for
            _ <- openInvite(state, code).toRight(BadInvite)
            _ <- check(UserId.hasOnlyOkLetters(userId), BadUserId)
          yield (state, Vector(Send(from, ToClient.UserIdChecked(userId, UserId.firstFree(userId, state.registry.isTaken)))))

      case (AcceptInvite(code, key, signature, profile), Some(challenge)) =>
        val codeHash = env.hash(code)
        state.registry.joinedWith(codeHash, key) match
          case Some(client) => // sent again by a client that never got the answer
            orFailed(used, from):
              for _ <- check(env.isSigned(challenge, key, signature), BadSignature) yield signedIn(used, from, client)
          case None =>
            orFailed(used, from):
              for
                invite <- openInvite(state, code).toRight(BadInvite)
                _      <- check(env.isSigned(challenge, key, signature), BadSignature)
                result <- join(used, from, codeHash, invite.inviteFor, key, profile)
              yield result

      case (SignIn(id, signature), Some(challenge)) =>
        orFailed(used, from):
          for
            client <- state.registry.clients.get(id).toRight(UnknownClient)
            _      <- check(env.isSigned(challenge, client.key, signature), BadSignature)
          yield signedIn(used, from, client)

      // The answer is always the same, so that nobody can find out who has which address.
      case (AskForMailLink(address, language), Some(_)) =>
        orFailed(state, from):
          for
            _ <- check(canMail, NotAllowed)
            _ <- check(Validate.isMailAddress(address), BadMessage)
          yield (state, Vector(Send(from, ToClient.MailLinkAsked(address)), MakeMailLinks(address, language)))

      case (_: LookAtInvite | _: CheckUserId | _: AcceptInvite | _: SignIn | _: AskForMailLink, None) => failed(state, from, BadMessage)
      case (snall: Snall, _) => failed(state, from, NotSignedIn, Some(snall.sendId))
      case _                 => failed(state, from, NotSignedIn)

  private def openInvite(state: State, code: InviteCode): Option[OpenInvite] =
    state.registry.openInvites.get(env.hash(code)).filter(_.canBeUsed(env.now()))

  private def lookAtInvite(state: State, from: ConnectionId, code: InviteCode): Result =
    def nameOf(snallian: SnallianId) = state.registry.snallians.get(snallian).map(_.name)
    def pathOf(leaf: LeafId) = state.registry.leaves.get(leaf).map(_.path)
    orFailed(state, from):
      for invite <- openInvite(state, code).toRight(BadInvite) yield
        val info = invite.inviteFor match
          case InviteFor.Person(_, by, leaf) => InviteInfo.ForPerson(by.flatMap(nameOf), leaf.flatMap(pathOf))
          case InviteFor.Group(by, leaf, _, _)  => InviteInfo.ForPerson(nameOf(by), pathOf(leaf))
          case InviteFor.NewClient(snallian)  => InviteInfo.ForClient(nameOf(snallian).getOrElse(""))
          case InviteFor.LostClient(snallian) => InviteInfo.ForClient(nameOf(snallian).getOrElse(""))
        (state, Vector(Send(from, ToClient.InviteFound(code, info))))

  private def join(
    state: State, from: ConnectionId, codeHash: String, inviteFor: InviteFor, key: PublicKey, profile: Option[Profile]
  ): Either[Reason, Result] =
    val clientId = ClientId(env.newId())
    inviteFor match
      case InviteFor.NewClient(snallian)  => Right(joinAgain(state, from, codeHash, Client(clientId, snallian, key)))
      case InviteFor.LostClient(snallian) => Right(joinAgain(state, from, codeHash, Client(clientId, snallian, key)))
      case InviteFor.Person(_, invitedBy, joined) => joinAsNew(state, from, codeHash, clientId, invitedBy, joined, key, profile)
      case InviteFor.Group(invitedBy, joined, _, _) => joinAsNew(state, from, codeHash, clientId, Some(invitedBy), Some(joined), key, profile)

  /** The other clients of the Snallian are told, in case it was someone else who had got hold of the link. */
  private def joinAgain(state: State, from: ConnectionId, codeHash: String, client: Client): Result =
    val (next, saved) = change(state, Change.ClientJoined(codeHash, client, env.now()))
    val told = toOwnClients(next, client.snallian, ownClients(next, client.snallian)) // the new one is not signed in yet
    val (last, sent) = signedIn(next, from, client)
    (last, saved ++ sent ++ told)

  private def ownClients(state: State, snallian: SnallianId): ToClient =
    val clients = state.registry.clientsOf(snallian)
    ToClient.OwnClients(clients.size, Millis(clients.flatMap(state.registry.joinedAt.get).map(_.value).maxOption.getOrElse(0L)))

  private def joinAsNew(
    state: State, from: ConnectionId, codeHash: String, clientId: ClientId, invitedBy: Option[SnallianId], joined: Option[LeafId],
    key: PublicKey, profile: Option[Profile],
  ): Either[Reason, Result] =
    for
      chosen <- profile.toRight(BadUserId)
      _      <- check(UserId.isOk(chosen.userId) && !state.registry.isTaken(chosen.userId), BadUserId)
      _      <- check(Validate.isNameOk(chosen.name), BadMessage)
    yield
      val snallian = Snallian(SnallianId(env.newId()), chosen.userId, chosen.name)
      val client = Client(clientId, snallian.id, key)
      val me = Leaf(LeafId(env.newId()), Tree.me(snallian.userId), LeafType.Channel, Some(snallian.id), Seq(snallian.id))
      val (registered, saved) = change(state, Change.SnallianJoined(codeHash, snallian, invitedBy, client, me, joined, env.now()))
      // What was written before does not count as unread for someone who is new.
      val (next, marked) = readAll(withLog(registered, me.id), snallian.id, registered.registry.leavesSeenBy(snallian.id).map(_.id))
      val told = joined.toVector.flatMap(leaf => tellAbout(next, leaf) ++ tellAboutGroup(next, leaf)) // the new Snallian is not signed in yet
      val (last, sent) = signedIn(next, from, client)
      (last, saved ++ marked ++ sent ++ told)

  private def signedIn(state: State, from: ConnectionId, client: Client): Result =
    val leaves = state.registry.leavesSeenBy(client.snallian)
    // Only those that the Snallian meets somewhere.
    val met = leaves.flatMap(l => l.members ++ (if l.isForEveryone then state.logs(l.id).writers else Set.empty)).toSet
      ++ state.registry.askedBy(client.snallian) ++ state.registry.hasAsked(client.snallian) + client.snallian
    val bookmarks = leaves.map(l => Bookmark(l.id, state.bookmark(client.snallian, l.id)))
    val branches = state.registry.snallians.get(client.snallian).toSeq.flatMap(state.registry.branchesOf)
    val message = ToClient.SignedIn(client.snallian, client.id, snallians(state, met), branches, leaves, bookmarks)
    val groups = leaves.filter(_.canInvite(client.snallian)).flatMap(l => groupInvite(state, l.id).map(g => ToClient.GroupInviteChanged(l.id, Some(g))))
    val mail = state.mails.get(client.snallian).map(address => ToClient.MailChanged(Some(address)))
    val questions = Some(directQuestions(state, client.snallian)).filter(_ != ToClient.DirectQuestions(Seq.empty, Seq.empty))
    val all = Vector(message, ownClients(state, client.snallian)) ++ mail ++ questions ++ groups
    (withConnection(state, from, Connection(client = Some(client))), all.map(Send(from, _)))

  /** None if there is no link for a group, or if it is too old. */
  private def groupInvite(state: State, leaf: LeafId): Option[GroupInvite] =
    state.registry.groupInvite(leaf).map(_._2).collect:
      case invite @ OpenInvite(InviteFor.Group(_, _, maxNbrOfPeople, Some(code)), _, nbrOfJoined) if env.now().value <= invite.until.value =>
        GroupInvite(code, maxNbrOfPeople, nbrOfJoined, invite.until)

  /** Only the one who can invite gets to know this. */
  private def tellAboutGroup(state: State, leafId: LeafId): Vector[Effect] =
    for
      leaf   <- state.registry.leaves.get(leafId).toVector
      (id, c) <- state.connections.toVector
      if c.client.exists(client => leaf.canInvite(client.snallian))
    yield Send(id, ToClient.GroupInviteChanged(leafId, groupInvite(state, leafId)))

  private def snallians(state: State, ids: Iterable[SnallianId]): Seq[Snallian] =
    ids.flatMap(state.registry.snallians.get).toSeq.sortBy(_.userId.value)

  /** Everyone who can see the leaf gets to know how it is now, and who the members are. */
  private def tellAbout(state: State, id: LeafId): Vector[Effect] =
    state.registry.leaves.get(id).toVector.flatMap: leaf =>
      toAllWhoSee(state, leaf, ToClient.Introduced(snallians(state, leaf.members))) ++
        toEachWhoSees(state, leaf)(snallian => ToClient.LeafChanged(state.registry.seenBy(snallian, leaf)))

  private def afterSignIn(state: State, from: ConnectionId, snallian: SnallianId, message: ToServer): Result =
    import ToServer.*
    message match
      case _: (Hello | CheckUserId | AcceptInvite | SignIn | AskForMailLink) => failed(state, from, BadMessage)

      case LookAtInvite(code) => lookAtInvite(state, from, code)

      case JoinLeaf(code) =>
        orFailed(state, from):
          for
            invite <- openInvite(state, code).toRight(BadInvite)
            leaf   <- invite.inviteFor match
              case InviteFor.Person(_, _, Some(leaf)) => Right(leaf)
              case InviteFor.Group(_, leaf, _, _)     => Right(leaf)
              case _                                  => Left(NotAllowed)
          yield seen(state, snallian, leaf) match
            case Right(known) => (state, Vector(Send(from, ToClient.LeafChanged(known)))) // already a member, so the link is not used up
            case Left(_) =>
              val (joined, saved) = change(state, Change.MemberJoined(env.hash(code), leaf, snallian, env.now()))
              val (next, marked) = readAll(joined, snallian, Seq(leaf))
              (next, saved ++ marked ++ tellAbout(next, leaf) ++ tellAboutGroup(next, leaf))

      case CreateLeaf(path, leafType) =>
        orFailed(state, from):
          for
            creator <- state.registry.snallians.get(snallian).toRight(NotAllowed)
            _       <- check(Tree.mayCreate(state.registry.branchesOf(creator), path), NotAllowed)
            _       <- check(state.registry.leafAt(path).isEmpty, PathTaken)
            _       <- check(state.registry.nbrOfLeavesOwnedBy(snallian) < Protocol.MaxNbrOfOwnLeaves, NotAllowed)
          yield
            val leaf = Leaf(LeafId(env.newId()), path, leafType, Some(snallian), Seq(snallian))
            val (next, saved) = createLeaf(state, leaf)
            (next, saved ++ tellAbout(next, leaf.id))

      case RenameLeaf(leafId, name) =>
        orFailed(state, from):
          for
            old     <- seen(state, snallian, leafId)
            self    <- state.registry.snallians.get(snallian).toRight(NotAllowed)
            renamed <- old.renamed(name, snallian, state.registry.branchesOf(self)).toRight(NotAllowed)
            _       <- check(state.registry.leafAt(renamed.path).forall(_.id == leafId), PathTaken)
          yield
            if renamed.path == old.path then (state, Vector(Send(from, ToClient.LeafChanged(old))))
            else
              val now = env.now()
              val (moved, saved) = change(state, Change.LeafMoved(leafId, renamed.path, now))
              val (next, written, entry) = write(moved, snallian, leafId, Event.Moved(snallian, now, old.path, renamed.path))
              val told = toAllWhoSee(next, renamed, ToClient.Entries(leafId, Seq(entry), entry.nr))
              (next, saved ++ written ++ tellAbout(next, leafId) ++ told)

      case AskDirect(other)           => askDirect(state, from, DirectQuestion(snallian, other))
      case AnswerDirect(other, isYes) => answerDirect(state, from, DirectQuestion(other, snallian), isYes)
      case CloseDirect(leaf)          => setClosed(state, from, snallian, leaf, isClosed = true)
      case OpenDirect(leaf)           => setClosed(state, from, snallian, leaf, isClosed = false)

      case Invite(leafId, name) =>
        orFailed(state, from):
          for
            leaf <- seen(state, snallian, leafId)
            _    <- check(leaf.canInvite(snallian), NotAllowed)
            _    <- check(Validate.isNameOk(name), BadMessage)
          yield sendInvite(state, from, name, InviteFor.Person(name, invitedBy = Some(snallian), leaf = Some(leafId)))

      case InviteGroup(leafId, maxNbrOfPeople) =>
        orFailed(state, from):
          for
            leaf <- seen(state, snallian, leafId)
            _    <- check(leaf.canInvite(snallian), NotAllowed)
            _    <- check(maxNbrOfPeople >= 1 && maxNbrOfPeople <= Protocol.MaxNbrInGroup, BadMessage)
          yield
            val (closed, saved) = closeGroupInvite(state, leafId)
            val code = newCode()
            val (next, created) = inviteWith(closed, code, InviteFor.Group(snallian, leafId, maxNbrOfPeople, Some(code)))
            (next, saved ++ created ++ (Send(from, ToClient.Invited(leaf.path.text, code)) +: tellAboutGroup(next, leafId)))

      case CloseGroupInvite(leafId) =>
        orFailed(state, from):
          for
            leaf <- seen(state, snallian, leafId)
            _    <- check(leaf.canInvite(snallian), NotAllowed)
          yield
            val (next, saved) = closeGroupInvite(state, leafId)
            (next, saved ++ tellAboutGroup(next, leafId))

      // Not for anyone else, since the link gives access to everything that the Snallian can see.
      case InviteClient(ownerId) =>
        orFailed(state, from):
          for
            _     <- check(ownerId == snallian, NotAllowed)
            owner <- state.registry.snallians.get(ownerId).toRight(NotAllowed)
          yield sendInvite(state, from, owner.name, InviteFor.NewClient(ownerId))

      case SetMail(address, language) => sendMailCode(state, from, snallian, address, language)
      case ConfirmMail(code)          => confirmMail(state, from, snallian, code)
      case RemoveMail(address) =>
        if state.mails.get(snallian).contains(address) then withMail(state, snallian, None)
        else (state, Vector(Send(from, ToClient.MailChanged(state.mails.get(snallian)))))

      case Snall(leaf, sendId, content) => snall(state, from, snallian, leaf, sendId, content)

      case EditSnall(leafId, nr, content) =>
        changeSnall(state, from, snallian, leafId, nr): (leaf, old) =>
          for
            _ <- check(!leaf.isClosed && old.content.textIfAny.isDefined, NotAllowed)
            _ <- check(Validate.isContentOk(content), BadMessage)
          yield Option.when(old.content != content)(Event.Edited(snallian, env.now(), nr, content))
      // Also in a closed channel, since what one has written there can still be read.
      case DeleteSnall(leafId, nr) =>
        changeSnall(state, from, snallian, leafId, nr): (_, old) =>
          Right(Option.when(old.content.textIfAny.isDefined)(Event.Deleted(snallian, env.now(), nr)))

      case ReadLatest(leaf, maxNbrOfItems)     => read(state, from, snallian, leaf)(_.latest(maxNbrOfItems))
      case ReadAfter(leaf, nr, maxNbrOfItems)  => read(state, from, snallian, leaf)(_.after(nr, maxNbrOfItems))
      case ReadBefore(leaf, nr, maxNbrOfItems) => read(state, from, snallian, leaf)(_.before(nr, maxNbrOfItems))

      case MarkRead(leaf, nr) =>
        orFailed(state, from):
          for _ <- seen(state, snallian, leaf) yield
            val (next, moved) = moveBookmark(state, snallian, leaf, nr)
            if moved.nonEmpty then (next, moved)
            else (state, Vector(Send(from, ToClient.MarkedRead(leaf, state.bookmark(snallian, leaf)))))

  private def directQuestions(state: State, snallian: SnallianId): ToClient =
    ToClient.DirectQuestions(toMe = state.registry.askedBy(snallian), fromMe = state.registry.hasAsked(snallian))

  private def askDirect(state: State, from: ConnectionId, question: DirectQuestion): Result =
    val registry = state.registry
    registry.directLeaf(question.from, question.to) match
      case Some(leaf) => (state, Vector(Send(from, ToClient.LeafChanged(registry.seenBy(question.from, leaf)))))
      // Both want to. It is also so if this Snallian has said no before: the other one could otherwise see that.
      case None if registry.hasAsked(question.to).contains(question.from) => sayYes(state, question.reversed)
      // The answer must be the same if the other has said no.
      case None if registry.hasAsked(question.from).contains(question.to) => (state, Vector(Send(from, directQuestions(state, question.from))))
      case None =>
        orFailed(state, from):
          for
            _ <- check(question.from != question.to && registry.snallians.contains(question.to), NotAllowed)
            _ <- check(registry.hasAsked(question.from).size < Protocol.MaxNbrOfDirectQuestions, TooManyQuestions)
          yield
            val (next, saved) = change(state, Change.DirectAsked(question, env.now()))
            val introduced = toOwnClients(next, question.to, ToClient.Introduced(snallians(next, Seq(question.from))))
            (next, saved ++ introduced ++ tellAboutQuestions(next, question.to) ++ tellAboutQuestions(next, question.from))

  /** The one who asked is told only if the answer is yes. */
  private def answerDirect(state: State, from: ConnectionId, question: DirectQuestion, isYes: Boolean): Result =
    if !state.registry.directQuestions(question) then // already answered, perhaps on another client
      (state, Vector(Send(from, directQuestions(state, question.to))))
    else if isYes then sayYes(state, question)
    else
      val (next, saved) = change(state, Change.DirectDeclined(question, env.now()))
      (next, saved ++ tellAboutQuestions(next, question.to))

  private def sayYes(state: State, question: DirectQuestion): Result =
    val userIds = Seq(question.from, question.to).flatMap(state.registry.snallians.get).map(_.userId)
    userIds match
      case Seq(asker, answerer) =>
        val now = env.now()
        val members = Seq(question.from, question.to)
        val leaf = Leaf(LeafId(env.newId()), Tree.direct(asker, answerer), LeafType.Channel, owner = None, members)
        val (linked, saved) = change(state, Change.DirectAccepted(question, leaf, now))
        // It is unread for the one who asked, who then sees that there is an answer.
        val (next, written, _) = write(withLog(linked, leaf.id), question.to, leaf.id, Event.SaidYes(question.to, now))
        (next, saved ++ written ++ tellAbout(next, leaf.id) ++ members.flatMap(tellAboutQuestions(next, _)))
      case _ => (state, Vector.empty) // Snallians are never removed

  private def setClosed(state: State, from: ConnectionId, snallian: SnallianId, leafId: LeafId, isClosed: Boolean): Result =
    orFailed(state, from):
      for
        leaf <- seen(state, snallian, leafId)
        _    <- check(leaf.isDirect, NotAllowed)
      yield
        if leaf.closedBy.contains(snallian) == isClosed then
          (state, Vector(Send(from, ToClient.LeafChanged(state.registry.seenBy(snallian, leaf)))))
        else
          val now = env.now()
          val (next, saved) = change(state, if isClosed then Change.DirectClosed(leafId, snallian, now) else Change.DirectOpened(leafId, snallian, now))
          (next, saved ++ tellAbout(next, leafId))

  private def tellAboutQuestions(state: State, snallian: SnallianId): Vector[Effect] =
    toOwnClients(state, snallian, directQuestions(state, snallian))

  private def sendMailCode(state: State, from: ConnectionId, snallian: SnallianId, text: String, language: String): Result =
    val address = text.toLowerCase
    orFailed(state, from):
      for
        _     <- check(canMail, NotAllowed)
        _     <- check(Validate.isMailAddress(address), BadMessage)
        self  <- state.registry.snallians.get(snallian).toRight(NotAllowed)
        now    = env.now()
        max    = Protocol.MaxNbrOfMailsPerDay
        quota <- state.quota.withOneMore(now, s"code to $address" -> max, s"code for ${snallian.value}" -> max, "code" -> MailQuota.MaxInTotal)
                   .toRight(TooManyMails)
      yield
        val code = env.newDigits(Protocol.MailCodeLength)
        val until = Millis(now.value + Protocol.MailCodeMinutes * 60L * 1000)
        val waiting = state.unconfirmedMails + (snallian -> UnconfirmedMail(address, code, until, Core.MaxNbrOfMailAttempts))
        (
          state.copy(unconfirmedMails = waiting, quota = quota),
          Vector(Send(from, ToClient.MailCodeSent(address)), SendMail(Mail.Code(address, language, self.userId, code))),
        )

  private def confirmMail(state: State, from: ConnectionId, snallian: SnallianId, code: String): Result =
    state.unconfirmedMails.get(snallian).filter(_.until.value >= env.now().value) match
      case Some(mail) if mail.code == code =>
        withMail(state.copy(unconfirmedMails = state.unconfirmedMails - snallian), snallian, Some(mail.address))
      case Some(mail) if mail.attemptsLeft > 1 =>
        val fewer = mail.copy(attemptsLeft = mail.attemptsLeft - 1)
        failed(state.copy(unconfirmedMails = state.unconfirmedMails + (snallian -> fewer)), from, BadMailCode)
      case _ => failed(state.copy(unconfirmedMails = state.unconfirmedMails - snallian), from, BadMailCode)

  /** Links that have been sent to the address before do not work any more. */
  private def withMail(state: State, snallian: SnallianId, address: Option[String]): Result =
    val (closed, saved) = state.registry.linksForLost(snallian).foldLeft((state, Vector.empty[Effect])):
      case ((s, effects), codeHash) =>
        val (next, more) = change(s, Change.InviteClosed(codeHash, env.now()))
        (next, effects ++ more)
    val next = closed.copy(mails = address.fold(state.mails - snallian)(a => state.mails + (snallian -> a)))
    val all = next.mails.map(MailAddress(_, _)).toSeq.sortBy(_.snallian.value)
    (next, (saved :+ SaveMails(all)) ++ toOwnClients(next, snallian, ToClient.MailChanged(address)))

  /** A mail with one link for each Snallian who has this address. Nothing happens if there is none, or if too many have been sent. */
  def mailLinks(state: State, text: String, language: String): Result =
    val address = text.toLowerCase
    val owners = state.mails.collect { case (snallian, `address`) => snallian }.toSeq.flatMap(state.registry.snallians.get).sortBy(_.userId.value)
    val limits = Seq(s"link to $address" -> Protocol.MaxNbrOfMailsPerDay, "link" -> MailQuota.MaxInTotal)
    // Only for addresses that are known, so that a stranger cannot fill the memory with others.
    state.quota.withOneMore(env.now(), limits*).filter(_ => canMail && owners.nonEmpty) match
      case None => (state, Vector.empty)
      case Some(quota) =>
        val start = (state.copy(quota = quota), Vector.empty[Effect], Vector.empty[(UserId, InviteCode)])
        val (next, saved, links) = owners.foldLeft(start):
          case ((s, effects, links), owner) =>
            val (invited, more, code) = invite(s, InviteFor.LostClient(owner.id))
            (invited, effects ++ more, links :+ (owner.userId -> code))
        (next, saved :+ SendMail(Mail.Links(address, language, links)))

  private def toOwnClients(state: State, snallian: SnallianId, message: ToClient): Vector[Effect] =
    state.connections.toVector.collect { case (id, c) if c.client.exists(_.snallian == snallian) => Send(id, message) }

  /** Only forward, since another client of the Snallian may have shown more. All clients of the Snallian are told, and nobody else. */
  private def moveBookmark(state: State, snallian: SnallianId, leaf: LeafId, nr: EntryNr): Result =
    val to = EntryNr(nr.value.min(state.logs(leaf).lastNr.value))
    if to.value <= state.bookmark(snallian, leaf).value then (state, Vector.empty)
    else
      val moved = BookmarkMoved(snallian, leaf, to)
      (state.withBookmark(moved), SaveBookmark(moved) +: toOwnClients(state, snallian, ToClient.MarkedRead(leaf, to)))

  private def readAll(state: State, snallian: SnallianId, leaves: Seq[LeafId]): Result =
    leaves.foldLeft((state, Vector.empty[Effect])):
      case ((s, effects), leaf) =>
        val (next, more) = moveBookmark(s, snallian, leaf, s.logs(leaf).lastNr)
        (next, effects ++ more)

  private def closeGroupInvite(state: State, leaf: LeafId): Result = state.registry.groupInvite(leaf) match
    case Some((codeHash, _)) => change(state, Change.InviteClosed(codeHash, env.now()))
    case None                => (state, Vector.empty)

  private def sendInvite(state: State, from: ConnectionId, name: String, inviteFor: InviteFor): Result =
    val (next, saved, code) = invite(state, inviteFor)
    (next, saved :+ Send(from, ToClient.Invited(name, code)))

  /** A leaf that the Snallian may not see gets the same answer as one that does not exist. */
  private def seen(state: State, snallian: SnallianId, leaf: LeafId): Either[Reason, Leaf] =
    state.registry.leaves.get(leaf).filter(_.canBeSeenBy(snallian)).toRight(UnknownLeaf)

  private def snall(
    state: State, from: ConnectionId, snallian: SnallianId, leafId: LeafId, sendId: SendId, content: Content
  ): Result =
    orFailed(state, from, Some(sendId)):
      for
        leaf <- seen(state, snallian, leafId)
        _    <- check(Validate.isContentOk(content), BadMessage)
        _    <- check(Validate.isSendIdOk(sendId), BadMessage)
        log = state.logs(leafId)
        // One that was saved before the channel was closed is answered below.
        _    <- check(!leaf.isClosed || log.findSnall(snallian, sendId).isDefined, NotAllowed)
      yield
        log.findSnall(snallian, sendId) match
          case Some(entry) => // sent again by a client that was unsure: answer, but do not save it twice
            (state, Vector(Send(from, ToClient.Entries(leafId, Seq(entry), log.lastNr))))
          case None =>
            val (next, saved, entry) = write(state, snallian, leafId, Event.Snalled(snallian, env.now(), sendId, content))
            // Members already know each other.
            val isNewHere = leaf.isForEveryone && !log.hasSnallBy(snallian)
            val introduced =
              if isNewHere then toAllWhoSee(next, leaf, ToClient.Introduced(snallians(next, Seq(snallian)))) else Vector.empty
            val told = toAllWhoSee(next, leaf, ToClient.Entries(leafId, Seq(entry), entry.nr))
            (next, saved ++ introduced ++ told)

  /** Only the one who wrote a snall can change it.
    * @param toEvent what to write in the leaf, or nothing if the snall already is as it should be
    */
  private def changeSnall(state: State, from: ConnectionId, snallian: SnallianId, leafId: LeafId, nr: EntryNr)(
    toEvent: (Leaf, Event.Snalled) => Either[Reason, Option[Event]]
  ): Result =
    orFailed(state, from):
      for
        leaf  <- seen(state, snallian, leafId)
        log = state.logs(leafId)
        old   <- log.snall(nr).filter(_.by == snallian).toRight(NotAllowed)
        event <- toEvent(leaf, old)
      yield event match
        case Some(event) =>
          val (next, saved, entry) = write(state, snallian, leafId, event)
          (next, saved ++ toAllWhoSee(next, leaf, ToClient.Entries(leafId, Seq(entry), entry.nr)))
        case None => (state, Vector(Send(from, ToClient.Entries(leafId, Seq(Entry(nr, old)), log.lastNr))))

  /** Adds something that a Snallian has done to the log of a leaf. */
  private def write(state: State, by: SnallianId, leaf: LeafId, event: Event): (State, Vector[Effect], Entry) =
    val log = state.logs(leaf)
    val (longer, entry) = log.add(event)
    val written = state.copy(logs = state.logs + (leaf -> longer))
    // What one has done oneself is not unread. But if there is something unread before it, the Snallian should not miss that.
    val hadReadAll = state.bookmark(by, leaf) == log.lastNr
    val (next, marked) = if hadReadAll then moveBookmark(written, by, leaf, entry.nr) else (written, Vector.empty)
    (next, SaveEntry(leaf, entry) +: marked, entry)

  private def read(state: State, from: ConnectionId, snallian: SnallianId, leaf: LeafId)(entries: EventLog => Seq[Entry]): Result =
    orFailed(state, from):
      for _ <- seen(state, snallian, leaf) yield
        val log = state.logs(leaf)
        (state, Vector(Send(from, ToClient.Entries(leaf, entries(log), log.lastNr))))

  /** A new invitation. The code is not kept anywhere, so this is the only chance to pass it on. */
  def invite(state: State, inviteFor: InviteFor): (State, Vector[Effect], InviteCode) =
    val code = newCode()
    val (next, saved) = inviteWith(state, code, inviteFor)
    (next, saved, code)

  private def newCode(): InviteCode = InviteCode(env.newSecret())

  private def inviteWith(state: State, code: InviteCode, inviteFor: InviteFor): Result =
    change(state, Change.InviteCreated(env.hash(code), inviteFor, env.now()))

  /** The Snallian can then create leaves in this branch, and the owner before, if any, cannot. */
  def giveTopBranch(state: State, branch: Path, owner: SnallianId): Result = change(state, Change.TopBranchGiven(branch, owner, env.now()))

  def takeBackTopBranch(state: State, branch: Path): Result = change(state, Change.TopBranchTakenBack(branch, env.now()))

  /** A channel that belongs to snallo itself. */
  def createForEveryone(state: State, path: Path): Result =
    createLeaf(state, Leaf(LeafId(env.newId()), path, LeafType.Channel, owner = None, members = Seq.empty))

  private def createLeaf(state: State, leaf: Leaf): Result =
    val (next, saved) = change(state, Change.LeafCreated(leaf, env.now()))
    (withLog(next, leaf.id), saved)

  private def withLog(state: State, leaf: LeafId): State = state.copy(logs = state.logs + (leaf -> EventLog()))

  private def change(state: State, change: Change): Result =
    (state.copy(registry = state.registry.updated(change)), Vector(SaveChange(change)))

  private def withConnection(state: State, id: ConnectionId, connection: Connection): State =
    state.copy(connections = state.connections + (id -> connection))

  private def toAllWhoSee(state: State, leaf: Leaf, message: ToClient): Vector[Effect] = toEachWhoSees(state, leaf)(_ => message)

  private def toEachWhoSees(state: State, leaf: Leaf)(messageTo: SnallianId => ToClient): Vector[Effect] =
    for
      (id, c) <- state.connections.toVector
      client  <- c.client.toVector
      if leaf.canBeSeenBy(client.snallian)
    yield Send(id, messageTo(client.snallian))

  private def check(isOk: Boolean, reason: Reason): Either[Reason, Unit] = Either.cond(isOk, (), reason)

  /** The result if everything was right, and otherwise an answer with the reason. */
  private def orFailed(state: State, to: ConnectionId, sendId: Option[SendId] = None)(result: Either[Reason, Result]): Result =
    result.fold(reason => failed(state, to, reason, sendId), identity)

  private def failed(state: State, to: ConnectionId, reason: Reason, sendId: Option[SendId] = None): Result =
    (state, Vector(Send(to, ToClient.Failed(reason, sendId))))

object Core:
  /** With so few, nobody can guess a code with six digits. */
  private val MaxNbrOfMailAttempts = 5
