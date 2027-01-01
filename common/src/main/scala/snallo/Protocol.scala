package snallo

import language.experimental.safe

object Protocol:
  /** Increased when a change would stop older clients or servers from working. */
  val Version = 4

  val MaxTextLength = 4000
  val MaxNameLength = 40
  val MaxSendIdLength = 64

  /** The server never sends more entries than this at a time, even if a client asks for more. */
  val MaxNbrOfItems = 200

  /** How many leaves a Snallian can own. */
  val MaxNbrOfOwnLeaves = 100

  /** How many other paths a leaf can have had. */
  val MaxNbrOfEarlierPaths = 20

  /** How many a Snallian can have asked about direct messages without having got a yes. */
  val MaxNbrOfDirectQuestions = 20

  /** How many can join with the same link. */
  val MaxNbrInGroup = 100

  /** An invitation can be used for this long. */
  val InviteDays = 7

  /** A link that is sent by mail, to someone who has lost all clients, works for this long. */
  val MailLinkMinutes = 60

  /** The code that shows that a mail address belongs to a Snallian. */
  val MailCodeMinutes = 30
  val MailCodeLength = 6

  /** How many mails of the same kind snallo sends to the same address, or for the same Snallian. */
  val MaxNbrOfMailsPerDay = 5

  /** What a snall said before it was edited or deleted is kept for this long, if the server does not say anything else. */
  val PurgeAfterDays = 30

  /** Whoever runs a server should not keep a backup longer than this. What is deleted is then gone after this and the days above. */
  val MaxBackupDays = 60

  /** What a client signs. The prefix makes the signature useless for anything else than signing in to snallo. */
  def textToSign(challenge: Challenge): String = s"snallo-1:${challenge.value}"

/** From a client to the server. */
enum ToServer:
  case Hello(version: Int)
  case LookAtInvite(code: InviteCode)
  case CheckUserId(code: InviteCode, userId: UserId)
  case AcceptInvite(code: InviteCode, key: PublicKey, signature: Signature, profile: Option[Profile])
  case SignIn(client: ClientId, signature: Signature)
  case AskForMailLink(address: String, language: String)
  case JoinLeaf(code: InviteCode)
  case CreateLeaf(path: Path, leafType: LeafType)
  case RenameLeaf(leaf: LeafId, name: String)
  case AskDirect(snallian: SnallianId)
  case AnswerDirect(snallian: SnallianId, isYes: Boolean)
  case CloseDirect(leaf: LeafId)
  case OpenDirect(leaf: LeafId)
  case Invite(leaf: LeafId, name: String)
  case InviteGroup(leaf: LeafId, maxNbrOfPeople: Int)
  case CloseGroupInvite(leaf: LeafId)
  case InviteClient(snallian: SnallianId)
  case SetMail(address: String, language: String)
  case ConfirmMail(code: String)
  case RemoveMail(address: String)
  case Snall(leaf: LeafId, sendId: SendId, content: Content)
  case EditSnall(leaf: LeafId, snall: EntryNr, content: Content)
  case DeleteSnall(leaf: LeafId, snall: EntryNr)
  case ReadLatest(leaf: LeafId, maxNbrOfItems: Int)
  case ReadAfter(leaf: LeafId, nr: EntryNr, maxNbrOfItems: Int)
  case ReadBefore(leaf: LeafId, nr: EntryNr, maxNbrOfItems: Int)
  case MarkRead(leaf: LeafId, nr: EntryNr)

/** From the server to a client. */
enum ToClient:
  /** @param build of the web client that the server hands out, see `Build`. Empty if the server does not tell.
    * @param purgeAfterDays how long the server keeps what a snall said before it was edited or deleted
    */
  case Welcome(version: Int, challenge: Challenge, canMail: Boolean, build: String = "", purgeAfterDays: Int = Protocol.PurgeAfterDays)
  case InviteFound(code: InviteCode, invite: InviteInfo)
  case UserIdChecked(userId: UserId, suggestion: UserId)
  case SignedIn(
    snallian: SnallianId, client: ClientId, snallians: Seq[Snallian], branches: Seq[Path], leaves: Seq[Leaf], bookmarks: Seq[Bookmark]
  )
  case MailLinkAsked(address: String)
  case OwnClients(nbrOfClients: Int, latest: Millis)
  case MailCodeSent(address: String)
  case MailChanged(address: Option[String])
  case Introduced(snallians: Seq[Snallian])
  case LeafChanged(leaf: Leaf)
  case DirectQuestions(toMe: Seq[SnallianId], fromMe: Seq[SnallianId])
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
  case WrongVersion, BadInvite, BadUserId, UnknownClient, BadSignature, NotSignedIn, NotAllowed, UnknownLeaf, PathTaken, TooManyQuestions, BadMailCode, TooManyMails, BadMessage
