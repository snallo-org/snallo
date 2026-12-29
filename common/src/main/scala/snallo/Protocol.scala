package snallo

import language.experimental.safe

object Protocol:
  /** Increased when a change would stop older clients or servers from working. */
  val Version = 2

  val MaxTextLength = 4000
  val MaxNameLength = 40
  val MaxSendIdLength = 64

  /** The server never sends more entries than this at a time, even if a client asks for more. */
  val MaxNbrOfItems = 200

  /** An invitation can be used for this long. */
  val InviteDays = 7

  /** What a client signs. The prefix makes the signature useless for anything else than signing in to snallo. */
  def textToSign(challenge: Challenge): String = s"snallo-1:${challenge.value}"

/** From a client to the server. */
enum ToServer:
  case Hello(version: Int)
  case AcceptInvite(code: InviteCode, key: PublicKey, signature: Signature)
  case SignIn(client: ClientId, signature: Signature)
  case Invite(name: String)
  case InviteClient(snallian: SnallianId)
  case Snall(channel: ChannelId, sendId: SendId, content: Content)
  case ReadLatest(channel: ChannelId, maxNbrOfItems: Int)
  case ReadAfter(channel: ChannelId, nr: EntryNr, maxNbrOfItems: Int)
  case ReadBefore(channel: ChannelId, nr: EntryNr, maxNbrOfItems: Int)

/** From the server to a client. */
enum ToClient:
  case Welcome(version: Int, challenge: Challenge)
  case SignedIn(snallian: SnallianId, client: ClientId, snallians: Seq[Snallian], channels: Seq[Channel])
  case SnallianJoined(snallian: Snallian)
  case Invited(name: String, code: InviteCode)
  case Entries(channel: ChannelId, entries: Seq[Entry], lastNr: EntryNr)
  case Failed(reason: Reason, sendId: Option[SendId])

enum Reason:
  case WrongVersion, BadInvite, UnknownClient, BadSignature, NotSignedIn, NotAllowed, UnknownChannel, BadMessage
