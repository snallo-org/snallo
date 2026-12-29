package snallo.server

import language.experimental.safe
import snallo.*

case class Client(id: ClientId, snallian: SnallianId, key: PublicKey)

/** What an invitation is for. */
enum InviteFor:
  /** @param name what the inviter calls the person, who chooses another name when joining
    * @param leaf nothing if the person is only invited to snallo
    */
  case Person(name: String, invitedBy: Option[SnallianId], leaf: Option[LeafId])
  case NewClient(snallian: SnallianId)

/** An invitation that has not been used, and when it was created. */
case class OpenInvite(inviteFor: InviteFor, at: Millis):
  def isTooOld(now: Millis): Boolean = now.value - at.value > Protocol.InviteDays * 24L * 60 * 60 * 1000

/** Something that has changed among Snallians, clients, invitations and leaves. This is what is stored on disk.
  * The code of an invitation is never stored, only a hash of it.
  */
enum Change:
  case LeafCreated(leaf: Leaf, at: Millis)
  case InviteCreated(codeHash: String, inviteFor: InviteFor, at: Millis)
  /** Someone is new to snallo, and gets a leaf for notes. All in one change, so that a crash cannot leave a half.
    * @param joined the leaf that the invitation was for, if any
    */
  case SnallianJoined(
    codeHash: String, snallian: Snallian, invitedBy: Option[SnallianId], client: Client, me: Leaf, joined: Option[LeafId], at: Millis
  )
  case MemberJoined(codeHash: String, leaf: LeafId, snallian: SnallianId, at: Millis)
  case ClientJoined(codeHash: String, client: Client, at: Millis)

/** The Snallians, clients, invitations and leaves that all changes so far have led to. */
case class Registry(
  snallians: Map[SnallianId, Snallian] = Map.empty,
  inviters: Map[SnallianId, SnallianId] = Map.empty,
  clients: Map[ClientId, Client] = Map.empty,
  openInvites: Map[String, OpenInvite] = Map.empty,
  usedInvites: Map[String, ClientId] = Map.empty, // only those that let a client in
  leaves: Map[LeafId, Leaf] = Map.empty,
):
  import Change.*

  def updated(change: Change): Registry = change match
    case LeafCreated(leaf, _) => withLeaf(leaf)
    case InviteCreated(codeHash, inviteFor, at) =>
      copy(openInvites = openInvites + (codeHash -> OpenInvite(inviteFor, at)))
    case SnallianJoined(codeHash, snallian, invitedBy, client, me, joined, _) =>
      copy(
        snallians = snallians + (snallian.id -> snallian),
        inviters = inviters ++ invitedBy.map(snallian.id -> _),
      ).withClient(codeHash, client).withLeaf(me).withMember(joined, snallian.id)
    case MemberJoined(codeHash, leaf, snallian, _) =>
      copy(openInvites = openInvites - codeHash).withMember(Some(leaf), snallian)
    case ClientJoined(codeHash, client, _) => withClient(codeHash, client)

  private def withLeaf(leaf: Leaf): Registry = copy(leaves = leaves + (leaf.id -> leaf))

  private def withMember(leaf: Option[LeafId], snallian: SnallianId): Registry =
    leaf.flatMap(leaves.get).filterNot(_.members.contains(snallian)).fold(this)(l => withLeaf(l.copy(members = l.members :+ snallian)))

  private def withClient(codeHash: String, client: Client): Registry = copy(
    clients = clients + (client.id -> client),
    openInvites = openInvites - codeHash,
    usedInvites = usedInvites + (codeHash -> client.id),
  )

  /** The client that joined with this invitation, if it has this key. */
  def joinedWith(codeHash: String, key: PublicKey): Option[Client] =
    usedInvites.get(codeHash).flatMap(clients.get).filter(_.key == key)

  def isTaken(userId: UserId): Boolean = snallians.values.exists(_.userId == userId)

  def leafAt(path: Path): Option[Leaf] = leaves.values.find(_.path == path)

  /** In an order that is always the same. */
  def leavesSeenBy(snallian: SnallianId): Seq[Leaf] =
    leaves.values.filter(_.canBeSeenBy(snallian)).toSeq.sortBy(_.path.text)

  def nbrOfLeavesOwnedBy(snallian: SnallianId): Int = leaves.values.count(_.owner.contains(snallian))
