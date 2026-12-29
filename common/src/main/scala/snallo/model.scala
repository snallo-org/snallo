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
  */
case class Leaf(id: LeafId, path: Path, leafType: LeafType, owner: Option[SnallianId], members: Seq[SnallianId]):
  def audience: Audience = Tree.audience(path)

  def isForEveryone: Boolean = audience == Audience.Everyone

  def canBeSeenBy(snallian: SnallianId): Boolean = isForEveryone || members.contains(snallian)

  def canInvite(snallian: SnallianId): Boolean = owner.contains(snallian) && audience == Audience.Members

/** A link that many can use to join a leaf. The owner of the leaf can see it, and how many who have used it.
  * @param until the link does not work after this
  */
case class GroupInvite(code: InviteCode, maxNbrOfPeople: Int, nbrOfJoined: Int, until: Millis)

/** How far a Snallian has read in a leaf: everything up to and including this entry. Others cannot see it. */
case class Bookmark(leaf: LeafId, nr: EntryNr)

/** What a Snallian has written. The server passes it on without looking inside. */
enum Content:
  case Plain(text: String)

/** Something that has happened in a leaf. */
enum Event:
  /** A snall, which is what a message on snallo is called. */
  case Snalled(by: SnallianId, at: Millis, sendId: SendId, content: Content)

/** A numbered line in an EventLog: an event and its place in the log.
  * A snall is referred to by the number of the entry where it was sent.
  */
case class Entry(nr: EntryNr, event: Event)
