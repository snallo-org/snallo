package snallo

import language.experimental.safe

/** Someone who uses snallo. A member is a Snallian who takes part in a channel.
  * @param name what others see. It does not have to be unique.
  */
case class Snallian(id: SnallianId, userId: UserId, name: String)

/** What a new person chooses. */
case class Profile(userId: UserId, name: String)

enum LeafType:
  case Channel

/** Something in the Snallo Tree. The path tells who can see it, see `Tree`.
  * @param owner   nobody if it belongs to snallo itself
  * @param members also the owner. Empty if it is for everyone.
  * @param earlierPaths where it has been before. They still lead to it, and nothing else can be there.
  */
case class Leaf(
  id: LeafId, path: Path, leafType: LeafType, owner: Option[SnallianId], members: Seq[SnallianId], earlierPaths: Seq[Path] = Seq.empty,
  closedBy: Seq[SnallianId] = Seq.empty
):
  def audience: Audience = Tree.audience(path)

  def isForEveryone: Boolean = audience == Audience.Everyone

  def canBeSeenBy(snallian: SnallianId): Boolean = isForEveryone || members.contains(snallian)

  /** Two Snallians, and never more, who both own it. It then has no other owner. */
  def isDirect: Boolean = Tree.isDirect(path)

  /** Nobody can write in a channel for direct messages that one of the two has closed. Each of them can only undo their own closing. */
  def isClosed: Boolean = closedBy.nonEmpty

  def closed(by: SnallianId): Leaf = if closedBy.contains(by) then this else copy(closedBy = closedBy :+ by)

  def opened(by: SnallianId): Leaf = copy(closedBy = closedBy.filterNot(_ == by))

  /** A channel for direct messages has one path for each of the two. */
  def seenBy(userId: UserId): Leaf =
    if isDirect && !path.isIn(Tree.home(userId)) then copy(path = Tree.fromOtherSide(path)) else this

  def canInvite(snallian: SnallianId): Boolean = owner.contains(snallian) && audience == Audience.Members

  /** Now or before. */
  def hasBeenAt(p: Path): Boolean = path == p || earlierPaths.contains(p)

  def movedTo(newPath: Path): Leaf = copy(path = newPath, earlierPaths = (earlierPaths :+ path).filterNot(_ == newPath))

  /** The leaf after it has got another name in the same branch, if the Snallian may do that.
    * @param ownBranches where the Snallian can create leaves
    */
  def renamed(name: String, by: SnallianId, ownBranches: Seq[Path]): Option[Leaf] =
    val newPath = path.branch / name
    val hasRoom = hasBeenAt(newPath) || earlierPaths.size < Protocol.MaxNbrOfEarlierPaths
    Option.when(canInvite(by) && Tree.mayCreate(ownBranches, newPath) && hasRoom)(movedTo(newPath))

/** A link that many can use to join a leaf. The owner of the leaf can see it, and how many who have used it.
  * @param until the link does not work after this
  */
case class GroupInvite(code: InviteCode, maxNbrOfPeople: Int, nbrOfJoined: Int, until: Millis)

/** How far a Snallian has read in a leaf: everything up to and including this entry. Others cannot see it. */
case class Bookmark(leaf: LeafId, nr: EntryNr)

/** What a Snallian has written. The server passes it on without looking inside. */
enum Content:
  case Plain(text: String)
  /** The Snallian has deleted it. Only the server writes this. */
  case Deleted(at: Millis)

  /** None if it has been deleted. */
  def textIfAny: Option[String] = this match
    case Plain(text) => Some(text)
    case Deleted(_)  => None

/** Something that has happened in a leaf. */
enum Event:
  /** A snall, which is what a message on snallo is called.
    * @param content  what it says now, see `EventLog`
    * @param editedAt the last time it was edited, if it has been
    */
  case Snalled(by: SnallianId, at: Millis, sendId: SendId, content: Content, editedAt: Option[Millis] = None)
  /** The leaf has got another path. */
  case Moved(by: SnallianId, at: Millis, from: Path, to: Path)
  /** Said yes to direct messages. It is the first thing in the channel. */
  case SaidYes(by: SnallianId, at: Millis)
  /** Changed what an earlier snall says. */
  case Edited(by: SnallianId, at: Millis, snall: EntryNr, content: Content)
  /** Deleted an earlier snall. */
  case Deleted(by: SnallianId, at: Millis, snall: EntryNr)

  /** Something about an earlier snall, and nothing new to read. */
  def isChange: Boolean = this match
    case _: (Edited | Deleted) => true
    case _                     => false

/** A numbered line in an EventLog: an event and its place in the log.
  * A snall is referred to by the number of the entry where it was sent.
  */
case class Entry(nr: EntryNr, event: Event)
