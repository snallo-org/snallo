package snallo.server

import language.experimental.safe
import snallo.*

/** Identifies a connection for as long as the server runs. */
case class ConnectionId(nr: Long)

/** What the server knows about a connection. It is signed in when `client` is defined. */
case class Connection(challenge: Option[Challenge] = None, client: Option[Client] = None)

case class State(
  registry: Registry = Registry(),
  logs: Map[ChannelId, EventLog] = Map.empty,
  connections: Map[ConnectionId, Connection] = Map.empty,
)

/** What has to be done after a message, in this order. */
enum Effect:
  case SaveChange(change: Change)
  case SaveEntry(channel: ChannelId, entry: Entry)
  case Send(to: ConnectionId, message: ToClient)
  case Close(connection: ConnectionId)

/** What the core needs from the outside: time, randomness and cryptography. Tests can decide what they are. */
trait Env:
  def now(): Millis
  def newId(): String
  def newSecret(): String
  def hash(code: InviteCode): String
  def isSigned(challenge: Challenge, key: PublicKey, signature: Signature): Boolean

/** The rules of the server, without network and files: a state and a message give a new state and some effects. */
class Core(env: Env):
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
        case (None, _)                    => failed(state, from, BadMessage)
        case (Some(m), None)              => beforeSignIn(state, from, connection, m)
        case (Some(m), Some(client))      => afterSignIn(state, from, client.snallian, m)

  private def beforeSignIn(state: State, from: ConnectionId, connection: Connection, message: ToServer): Result =
    import ToServer.*
    // A challenge can only be used once, whether the attempt succeeds or not.
    val used = withConnection(state, from, Connection())
    (message, connection.challenge) match
      case (Hello(Protocol.Version), _) =>
        val challenge = Challenge(env.newSecret())
        val next = withConnection(state, from, Connection(challenge = Some(challenge)))
        (next, Vector(Send(from, ToClient.Welcome(Protocol.Version, challenge))))

      case (Hello(_), _) =>
        val (next, effects) = failed(state, from, WrongVersion)
        (next, effects :+ Close(from))

      case (AcceptInvite(code, key, signature), Some(challenge)) =>
        val codeHash = env.hash(code)
        state.registry.joinedWith(codeHash, key) match
          case Some(client) => // sent again by a client that never got the answer
            orFailed(used, from):
              for _ <- check(env.isSigned(challenge, key, signature), BadSignature) yield signedIn(used, from, client)
          case None =>
            orFailed(used, from):
              for
                invite <- state.registry.openInvites.get(codeHash).filterNot(_.isTooOld(env.now())).toRight(BadInvite)
                _      <- check(env.isSigned(challenge, key, signature), BadSignature)
              yield join(used, from, codeHash, invite.inviteFor, key)

      case (SignIn(id, signature), Some(challenge)) =>
        orFailed(used, from):
          for
            client <- state.registry.clients.get(id).toRight(UnknownClient)
            _      <- check(env.isSigned(challenge, client.key, signature), BadSignature)
          yield signedIn(used, from, client)

      case (_: AcceptInvite | _: SignIn, None) => failed(state, from, BadMessage)
      case (snall: Snall, _)                     => failed(state, from, NotSignedIn, Some(snall.sendId))
      case _                                   => failed(state, from, NotSignedIn)

  private def join(state: State, from: ConnectionId, codeHash: String, inviteFor: InviteFor, key: PublicKey): Result =
    val clientId = ClientId(env.newId())
    inviteFor match
      case InviteFor.NewClient(snallian) =>
        val client = Client(clientId, snallian, key)
        val (next, saved) = change(state, Change.ClientJoined(codeHash, client, env.now()))
        val (last, sent) = signedIn(next, from, client)
        (last, saved ++ sent)

      case InviteFor.NewSnallian(name, invitedBy) =>
        val snallian = Snallian(SnallianId(env.newId()), name, invitedBy)
        val client = Client(clientId, snallian.id, key)
        val (next, saved) = change(state, Change.SnallianJoined(codeHash, snallian, client, env.now()))
        val told = toAllSignedIn(next, ToClient.SnallianJoined(snallian)) // the new Snallian is not signed in yet
        val (last, sent) = signedIn(next, from, client)
        (last, saved ++ sent ++ told)

  private def signedIn(state: State, from: ConnectionId, client: Client): Result =
    val registry = state.registry
    val message = ToClient.SignedIn(
      client.snallian,
      client.id,
      registry.snallians.values.toSeq.sortBy(_.id.value),
      registry.channels.values.toSeq.sortBy(_.id.value),
    )
    (withConnection(state, from, Connection(client = Some(client))), Vector(Send(from, message)))

  private def afterSignIn(state: State, from: ConnectionId, snallian: SnallianId, message: ToServer): Result =
    import ToServer.*
    message match
      case _: (Hello | AcceptInvite | SignIn) => failed(state, from, BadMessage)

      case Invite(name) =>
        orFailed(state, from):
          for
            _ <- check(state.registry.isAdmin(snallian), NotAllowed)
            _ <- check(Validate.isNameOk(name), BadMessage)
          yield sendInvite(state, from, name, InviteFor.NewSnallian(name, invitedBy = Some(snallian)))

      case InviteClient(ownerId) =>
        orFailed(state, from):
          for
            _     <- check(ownerId == snallian || state.registry.isAdmin(snallian), NotAllowed)
            owner <- state.registry.snallians.get(ownerId).toRight(NotAllowed)
          yield sendInvite(state, from, owner.name, InviteFor.NewClient(ownerId))

      case Snall(channel, sendId, content) => snall(state, from, snallian, channel, sendId, content)

      case ReadLatest(channel, maxNbrOfItems)     => read(state, from, channel)(_.latest(maxNbrOfItems))
      case ReadAfter(channel, nr, maxNbrOfItems)  => read(state, from, channel)(_.after(nr, maxNbrOfItems))
      case ReadBefore(channel, nr, maxNbrOfItems) => read(state, from, channel)(_.before(nr, maxNbrOfItems))

  private def sendInvite(state: State, from: ConnectionId, name: String, inviteFor: InviteFor): Result =
    val (next, saved, code) = invite(state, inviteFor)
    (next, saved :+ Send(from, ToClient.Invited(name, code)))

  private def snall(
    state: State, from: ConnectionId, snallian: SnallianId, channel: ChannelId, sendId: SendId, content: Content
  ): Result =
    orFailed(state, from, Some(sendId)):
      for
        log <- state.logs.get(channel).toRight(UnknownChannel)
        _   <- check(Validate.isContentOk(content), BadMessage)
        _   <- check(Validate.isSendIdOk(sendId), BadMessage)
      yield log.findSnall(snallian, sendId) match
        case Some(entry) => // sent again by a client that was unsure: answer, but do not save it twice
          (state, Vector(Send(from, ToClient.Entries(channel, Seq(entry), log.lastNr))))
        case None =>
          val (longer, entry) = log.add(Event.Snalled(snallian, env.now(), sendId, content))
          val next = state.copy(logs = state.logs + (channel -> longer))
          (next, SaveEntry(channel, entry) +: toAllSignedIn(next, ToClient.Entries(channel, Seq(entry), longer.lastNr)))

  private def read(state: State, from: ConnectionId, channel: ChannelId)(entries: EventLog => Seq[Entry]): Result =
    orFailed(state, from):
      for log <- state.logs.get(channel).toRight(UnknownChannel)
      yield (state, Vector(Send(from, ToClient.Entries(channel, entries(log), log.lastNr))))

  /** A new invitation. The code is not kept anywhere, so this is the only chance to pass it on. */
  def invite(state: State, inviteFor: InviteFor): (State, Vector[Effect], InviteCode) =
    val code = InviteCode(env.newSecret())
    val (next, saved) = change(state, Change.InviteCreated(env.hash(code), inviteFor, env.now()))
    (next, saved, code)

  def createChannel(state: State, name: String): Result =
    val channel = Channel(ChannelId(env.newId()), name)
    val (next, saved) = change(state, Change.ChannelCreated(channel, env.now()))
    (next.copy(logs = next.logs + (channel.id -> EventLog())), saved)

  private def change(state: State, change: Change): Result =
    (state.copy(registry = state.registry.updated(change)), Vector(SaveChange(change)))

  private def withConnection(state: State, id: ConnectionId, connection: Connection): State =
    state.copy(connections = state.connections + (id -> connection))

  private def toAllSignedIn(state: State, message: ToClient): Vector[Effect] =
    state.connections.toVector.collect { case (id, c) if c.client.isDefined => Send(id, message) }

  private def check(isOk: Boolean, reason: Reason): Either[Reason, Unit] = Either.cond(isOk, (), reason)

  /** The result if everything was right, and otherwise an answer with the reason. */
  private def orFailed(state: State, to: ConnectionId, sendId: Option[SendId] = None)(result: Either[Reason, Result]): Result =
    result.fold(reason => failed(state, to, reason, sendId), identity)

  private def failed(state: State, to: ConnectionId, reason: Reason, sendId: Option[SendId] = None): Result =
    (state, Vector(Send(to, ToClient.Failed(reason, sendId))))
