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

  /** How many leaves a Snallian can own. */
  val MaxNbrOfOwnLeaves = 100

  /** How many can join with the same link. */
  val MaxNbrInGroup = 100

  /** An invitation can be used for this long. */
  val InviteDays = 7

  /** What a client signs. The prefix makes the signature useless for anything else than signing in to snallo. */
  def textToSign(challenge: Challenge): String = s"snallo-1:${challenge.value}"

/** From a client to the server. */
enum ToServer:
  case Hello(version: Int)
  case LookAtInvite(code: InviteCode)
  case CheckUserId(code: InviteCode, userId: UserId)
  case AcceptInvite(code: InviteCode, key: PublicKey, signature: Signature, profile: Option[Profile])
  case SignIn(client: ClientId, signature: Signature)
  case JoinLeaf(code: InviteCode)
  case CreateLeaf(path: Path, leafType: LeafType)
  case Invite(leaf: LeafId, name: String)
  case InviteGroup(leaf: LeafId, maxNbrOfPeople: Int)
  case CloseGroupInvite(leaf: LeafId)
  case InviteClient(snallian: SnallianId)
  case Snall(leaf: LeafId, sendId: SendId, content: Content)
  case ReadLatest(leaf: LeafId, maxNbrOfItems: Int)
  case ReadAfter(leaf: LeafId, nr: EntryNr, maxNbrOfItems: Int)
  case ReadBefore(leaf: LeafId, nr: EntryNr, maxNbrOfItems: Int)
  case MarkRead(leaf: LeafId, nr: EntryNr)

/** From the server to a client. */
enum ToClient:
  case Welcome(version: Int, challenge: Challenge)
  case InviteFound(code: InviteCode, invite: InviteInfo)
  case UserIdChecked(userId: UserId, suggestion: UserId)
  case SignedIn(
    snallian: SnallianId, client: ClientId, snallians: Seq[Snallian], branches: Seq[Path], leaves: Seq[Leaf], bookmarks: Seq[Bookmark]
  )
  case Introduced(snallians: Seq[Snallian])
  case LeafChanged(leaf: Leaf)
  case Invited(name: String, code: InviteCode)
  case GroupInviteChanged(leaf: LeafId, invite: Option[GroupInvite])
  case Entries(leaf: LeafId, entries: Seq[Entry], lastNr: EntryNr)
  case MarkedRead(leaf: LeafId, nr: EntryNr)
  case Failed(reason: Reason, sendId: Option[SendId])

/** What someone who has the link may know about an invitation. */
enum InviteInfo:
  /** Also for each person in a group.
    * @param by   the name of the inviter, if it was a Snallian
    * @param path of the leaf that the person is invited to, if any
    */
  case ForPerson(by: Option[String], path: Option[Path])
  /** One more client of the Snallian with this name. */
  case ForClient(name: String)

enum Reason:
  case WrongVersion, BadInvite, BadUserId, UnknownClient, BadSignature, NotSignedIn, NotAllowed, UnknownLeaf, PathTaken, BadMessage
