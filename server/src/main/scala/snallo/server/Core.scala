package snallo.server

import snallo.*

/** Identifies a connection for as long as the server runs. */
case class ConnectionId(nr: Long)

/** What the server knows about a connection. It is signed in when `device` is defined. */
case class Connection(challenge: Option[Challenge] = None, device: Option[Device] = None)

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

/** Time and randomness, so that tests can decide what they are. */
trait Env:
  def now(): Millis
  def newId(): String
  def newSecret(): String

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
      case Some(connection) => (message, connection.device) match
        case (None, _)                    => failed(state, from, BadMessage)
        case (Some(m), None)              => beforeSignIn(state, from, connection, m)
        case (Some(m), Some(device))      => afterSignIn(state, from, device.member, m)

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
        val codeHash = Crypto.hash(code)
        state.registry.openInvites.get(codeHash) match
          case None => failed(used, from, BadInvite)
          case _ if !Crypto.isSigned(challenge, key, signature) => failed(used, from, BadSignature)
          case Some(inviteFor) => join(used, from, codeHash, inviteFor, key)

      case (SignIn(id, signature), Some(challenge)) =>
        state.registry.devices.get(id) match
          case None => failed(used, from, UnknownDevice)
          case Some(device) if !Crypto.isSigned(challenge, device.key, signature) => failed(used, from, BadSignature)
          case Some(device) => signedIn(used, from, device)

      case (_: AcceptInvite | _: SignIn, None) => failed(state, from, BadMessage)
      case (post: Post, _)                     => failed(state, from, NotSignedIn, Some(post.sendId))
      case _                                   => failed(state, from, NotSignedIn)

  private def join(state: State, from: ConnectionId, codeHash: String, inviteFor: InviteFor, key: PublicKey): Result =
    val deviceId = DeviceId(env.newId())
    inviteFor match
      case InviteFor.NewDevice(member) =>
        val device = Device(deviceId, member, key)
        val (next, saved) = change(state, Change.DeviceJoined(codeHash, device, env.now()))
        val (last, sent) = signedIn(next, from, device)
        (last, saved ++ sent)

      case InviteFor.NewMember(name, invitedBy) =>
        val member = Member(MemberId(env.newId()), name, invitedBy)
        val device = Device(deviceId, member.id, key)
        val (next, saved) = change(state, Change.MemberJoined(codeHash, member, device, env.now()))
        val told = toAllSignedIn(next, ToClient.MemberJoined(member)) // the new member is not signed in yet
        val (last, sent) = signedIn(next, from, device)
        (last, saved ++ sent ++ told)

  private def signedIn(state: State, from: ConnectionId, device: Device): Result =
    val registry = state.registry
    val message = ToClient.SignedIn(
      device.member,
      device.id,
      registry.members.values.toSeq.sortBy(_.id.value),
      registry.channels.values.toSeq.sortBy(_.id.value),
    )
    (withConnection(state, from, Connection(device = Some(device))), Vector(Send(from, message)))

  private def afterSignIn(state: State, from: ConnectionId, member: MemberId, message: ToServer): Result =
    import ToServer.*
    message match
      case _: (Hello | AcceptInvite | SignIn) => failed(state, from, BadMessage)

      case Invite(name) =>
        if !state.registry.isAdmin(member) then failed(state, from, NotAllowed)
        else if !Validate.isNameOk(name) then failed(state, from, BadMessage)
        else sendInvite(state, from, name, InviteFor.NewMember(name, invitedBy = Some(member)))

      case InviteDevice(owner) =>
        state.registry.members.get(owner) match
          case Some(m) if owner == member || state.registry.isAdmin(member) =>
            sendInvite(state, from, m.name, InviteFor.NewDevice(owner))
          case _ => failed(state, from, NotAllowed)

      case Post(channel, sendId, content) => post(state, from, member, channel, sendId, content)

      case ReadLatest(channel, maxNbrOfItems)     => read(state, from, channel)(_.latest(maxNbrOfItems))
      case ReadAfter(channel, nr, maxNbrOfItems)  => read(state, from, channel)(_.after(nr, maxNbrOfItems))
      case ReadBefore(channel, nr, maxNbrOfItems) => read(state, from, channel)(_.before(nr, maxNbrOfItems))

  private def sendInvite(state: State, from: ConnectionId, name: String, inviteFor: InviteFor): Result =
    val (next, saved, code) = invite(state, inviteFor)
    (next, saved :+ Send(from, ToClient.Invited(name, code)))

  private def post(
    state: State, from: ConnectionId, member: MemberId, channel: ChannelId, sendId: SendId, content: Content
  ): Result =
    state.logs.get(channel) match
      case None => failed(state, from, UnknownChannel, Some(sendId))
      case _ if !Validate.isContentOk(content) || !Validate.isSendIdOk(sendId) =>
        failed(state, from, BadMessage, Some(sendId))
      case Some(log) => log.findPosted(member, sendId) match
        case Some(entry) => // sent again by a client that was unsure: answer, but do not post twice
          (state, Vector(Send(from, ToClient.Entries(channel, Seq(entry), log.lastNr))))
        case None =>
          val (longer, entry) = log.add(Event.Posted(member, env.now(), sendId, content))
          val next = state.copy(logs = state.logs + (channel -> longer))
          (next, SaveEntry(channel, entry) +: toAllSignedIn(next, ToClient.Entries(channel, Seq(entry), longer.lastNr)))

  private def read(state: State, from: ConnectionId, channel: ChannelId)(entries: EventLog => Seq[Entry]): Result =
    state.logs.get(channel) match
      case None      => failed(state, from, UnknownChannel)
      case Some(log) => (state, Vector(Send(from, ToClient.Entries(channel, entries(log), log.lastNr))))

  /** A new invitation. The code is not kept anywhere, so this is the only chance to pass it on. */
  def invite(state: State, inviteFor: InviteFor): (State, Vector[Effect], InviteCode) =
    val code = InviteCode(env.newSecret())
    val (next, saved) = change(state, Change.InviteCreated(Crypto.hash(code), inviteFor, env.now()))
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
    state.connections.toVector.collect { case (id, c) if c.device.isDefined => Send(id, message) }

  private def failed(state: State, to: ConnectionId, reason: Reason, sendId: Option[SendId] = None): Result =
    (state, Vector(Send(to, ToClient.Failed(reason, sendId))))
