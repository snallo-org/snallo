package snallo.client

import language.experimental.safe
import snallo.*

/** Everything a client knows, and all that is needed to show it. */
case class ClientState(
  access: Access = Access.Starting,
  link: Link = Link.Offline(retryAt = None),
  nbrOfFailedAttempts: Int = 0,
  waitingSince: Option[Long] = None, // when the client sent something that has not been answered
  heardAt: Long = 0,                 // when something last came from the server
  me: Option[SnallianId] = None,
  snallians: Vector[Snallian] = Vector.empty,
  branches: Vector[Path] = Vector.empty, // where this Snallian can create leaves
  leaves: Vector[Leaf] = Vector.empty,
  histories: Map[LeafId, History] = Map.empty,
  bookmarks: Map[LeafId, EntryNr] = Map.empty, // how far this Snallian has read, on any client
  outbox: Vector[Outgoing] = Vector.empty,
  place: Option[Path] = None,   // where the user wants to be. At first it is one's own channel
  awaited: Option[Path] = None, // the user has asked to create or join this leaf, and goes there when it comes
  offer: Option[Offer] = None,
  profile: Option[Profile] = None,     // what a new person has chosen
  askedUserId: Option[UserId] = None,  // the last one that a new person was interested in
  checkedUserId: Option[CheckedUserId] = None,
  inviting: Option[Invitee] = None,      // waiting for the server to create an invitation
  groupInvites: Map[LeafId, GroupInvite] = Map.empty, // only in leaves where this Snallian can invite
  directToMe: Vector[SnallianId] = Vector.empty,   // they have asked about direct messages, and wait for an answer
  directFromMe: Vector[SnallianId] = Vector.empty, // they have not said yes yet
  invitation: Option[Invitation] = None,
  canMail: Boolean = false,              // the server can send mail
  purgeAfterDays: Int = Protocol.PurgeAfterDays, // how long the server keeps what has been deleted
  mail: Option[String] = None,           // the confirmed address of this Snallian
  mailToConfirm: Option[String] = None,  // a code has been sent to it
  mailProblem: Option[Reason] = None,
  ownClients: Option[OwnClients] = None,
  nbrOfKnownClients: Option[Int] = None, // it is saved, so that the user is told what happened while this client was closed
  wayBack: Option[WayBack] = None,
  notice: Option[Notice] = None,
):
  def isOnline: Boolean = link == Link.Online

  /** It has no key, or one that does not work. */
  def isOutside: Boolean = access match
    case Access.NoInvitation                 => true
    case Access.Refused(Reason.WrongVersion) => false
    case _: Access.Refused                   => true
    case _                                   => false

  def isAskingForWayBack: Boolean = wayBack.exists:
    case _: WayBack.Asking => true
    case _                 => false

  def canAskForInvitation: Boolean = isOnline && inviting.isEmpty

  def snallian(id: SnallianId): Option[Snallian] = snallians.find(_.id == id)

  /** Who uses this client. */
  def self: Option[Snallian] = me.flatMap(snallian)

  /** The leaf that has or has had this path, or if it is a branch, one of the leaves in it: preferably that for notes to oneself. */
  def leafAt(path: Path): Option[Leaf] =
    leaves.find(_.hasBeenAt(path)).orElse:
      leaves.filter(_.path.isIn(path)).sortBy(l => (!Tree.isMe(l.path), l.path.text)).headOption

  /** What is shown. None if there is nothing at the place, or nothing that this Snallian may see. */
  def leaf: Option[Leaf] = place.orElse(self.map(s => Tree.me(s.userId))).flatMap(leafAt)

  /** If this Snallian owns the leaf, and still has the branch that it is in. */
  def canRename(leaf: Leaf): Boolean = me.exists(leaf.canInvite) && branches.contains(leaf.path.branch)

  /** How it is with direct messages between this Snallian and another. */
  def direct(other: SnallianId): Direct =
    leaves.find(l => l.isDirect && l.members.contains(other)) match
      case Some(leaf)                          => Direct.Linked(leaf.path)
      case None if directToMe.contains(other)   => Direct.WaitsForMe
      case None if directFromMe.contains(other) => Direct.WaitsForOther
      case None                                => Direct.NotAsked

  /** Someone who can be asked about direct messages at the place where the user wants to be. */
  def directAtPlace: Option[Snallian] =
    for
      path  <- place if leaf.isEmpty && Tree.isDirect(path)
      self  <- self if path.isIn(Tree.home(self.userId))
      other <- snallians.find(s => s.userId.value == path.name && s.id != self.id)
    yield other

  def history(leaf: LeafId): History = histories.getOrElse(leaf, History())

  def bookmark(leaf: LeafId): EntryNr = bookmarks.getOrElse(leaf, EntryNr(0))

  def nbrOfUnread(leaf: LeafId): Long = history(leaf).nbrAfter(bookmark(leaf))

  def nbrOfUnread: Long = leaves.map(l => nbrOfUnread(l.id)).sum

  /** In another leaf than the one that is shown. */
  def hasUnreadElsewhere: Boolean = leaves.exists(l => !leaf.exists(_.id == l.id) && nbrOfUnread(l.id) > 0)

enum Direct:
  case NotAsked, WaitsForMe, WaitsForOther
  case Linked(path: Path)

/** The clients of this Snallian, also this one.
  * @param latest when the newest one was added
  */
case class OwnClients(nbrOfClients: Int, latest: Millis)

/** Someone who has lost all clients asks for a link by mail. */
enum WayBack:
  case Asking(address: String, language: String)
  /** The server never tells if it knows the address. */
  case Asked(address: String)
  /** The server cannot send mail. */
  case Impossible

/** May this client use snallo? */
enum Access:
  case Starting
  case NoInvitation
  /** The link has been opened, but the person has not said yes yet.
    * @param invite what it is for, when the server has told
    */
  case Invited(code: InviteCode, invite: Option[InviteInfo] = None)
  /** The client has a key, but does not know yet if the server has accepted it. */
  case Joining(code: InviteCode)
  /** @param unusedCode from a link that was opened although the client had already joined */
  case Joined(client: ClientId, unusedCode: Option[InviteCode] = None)
  /** The server has said no, and trying again would not help. */
  case Refused(reason: Reason)
  /** The key could not be saved where the client runs. */
  case CannotSaveKey

/** The connection to the server. Times are in milliseconds, according to the clock where the client runs. */
enum Link:
  case Offline(retryAt: Option[Long])
  case Connecting
  case WaitingForWelcome
  case SigningIn(challenge: Challenge)
  case Online

/** A snall that the server has not confirmed. If there is a problem it was refused, and is not sent again. */
case class Outgoing(leaf: LeafId, sendId: SendId, content: Content, problem: Option[Reason] = None)

/** This Snallian has opened a link to a leaf, but has not said yes yet. */
case class Offer(code: InviteCode, by: Option[String], path: Path)

/** The answer to if a userid is free. It is if the suggestion is the same. */
case class CheckedUserId(userId: UserId, suggestion: UserId):
  def isFree: Boolean = suggestion == userId

/** An invitation that this Snallian has just created, to be passed on. */
case class Invitation(invitee: Invitee, code: InviteCode)

enum Invitee:
  case Person(name: String)
  case Group(maxNbrOfPeople: Int)
  /** One more client of this Snallian. */
  case OwnClient

/** Something to tell the user once. */
enum Notice:
  /** The link is not for someone who already uses snallo. */
  case LinkNotUsed
  case NotDone(reason: Reason)
  /** This Snallian now uses snallo in one more place. */
  case NewClient
  /** The connection was lost before the server answered, so it is not known if it was done. */
  case NoAnswer
