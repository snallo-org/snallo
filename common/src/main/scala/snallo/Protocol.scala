package snallo

object Protocol:
  /** Increased when a change would stop older clients or servers from working. */
  val Version = 1

  val MaxTextLength = 4000
  val MaxNameLength = 40

/** From a client to the server. */
enum ToServer:
  case Hello(version: Int)
  case AcceptInvite(code: InviteCode, key: PublicKey, signature: Signature)
  case SignIn(device: DeviceId, signature: Signature)
  case Invite(name: String)
  case Say(channel: ChannelId, sendId: SendId, content: Content)
  case ReadAfter(channel: ChannelId, nr: EntryNr)

/** From the server to a client. */
enum ToClient:
  case Welcome(version: Int, challenge: Challenge)
  case SignedIn(member: MemberId, device: DeviceId, members: Seq[Member], channels: Seq[Channel])
  case MemberJoined(member: Member)
  case Invited(name: String, code: InviteCode)
  case Entries(channel: ChannelId, entries: Seq[Entry])
  case Refused(reason: Reason)

enum Reason:
  case WrongVersion, BadInvite, UnknownDevice, BadSignature, NotSignedIn, NotAllowed, UnknownChannel, BadMessage
