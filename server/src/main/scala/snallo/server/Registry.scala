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
  /** A link that many can use. There is at most one for each leaf.
    * @param code kept so that the owner can see the link again. The very first ones were made without it.
    */
  case Group(invitedBy: SnallianId, leaf: LeafId, maxNbrOfPeople: Int, code: Option[InviteCode] = None)
  case NewClient(snallian: SnallianId)
  /** As NewClient, but it was sent by mail to someone who has lost all clients, and works for a shorter time. */
  case LostClient(snallian: SnallianId)

/** An invitation that has not been used, or that is for a group, and when it was created. */
case class OpenInvite(inviteFor: InviteFor, at: Millis, nbrOfJoined: Int = 0):
  /** It cannot be used after this. */
  def until: Millis =
    val minutes = inviteFor match
      case _: InviteFor.LostClient => Protocol.MailLinkMinutes.toLong
      case _                       => Protocol.InviteDays * 24L * 60
    Millis(at.value + minutes * 60 * 1000)

  def canBeUsed(now: Millis): Boolean = now.value <= until.value && !isFull

  private def isFull: Boolean = inviteFor match
    case InviteFor.Group(_, _, maxNbrOfPeople, _) => nbrOfJoined >= maxNbrOfPeople
    case _                                     => false

/** Something that has changed among Snallians, clients, invitations and leaves. This is what is stored on disk.
  * The code of an invitation is not stored, only a hash of it, except for a group.
  */
enum Change:
  case LeafCreated(leaf: Leaf, at: Millis)
  case LeafMoved(leaf: LeafId, path: Path, at: Millis)
  case InviteCreated(codeHash: String, inviteFor: InviteFor, at: Millis)
  /** Someone is new to snallo, and gets a leaf for notes. All in one change, so that a crash cannot leave a half.
    * @param joined the leaf that the invitation was for, if any
    */
  case SnallianJoined(
    codeHash: String, snallian: Snallian, invitedBy: Option[SnallianId], client: Client, me: Leaf, joined: Option[LeafId], at: Millis
  )
  case MemberJoined(codeHash: String, leaf: LeafId, snallian: SnallianId, at: Millis)
  case ClientJoined(codeHash: String, client: Client, at: Millis)
  case InviteClosed(codeHash: String, at: Millis)
  /** Also when it gets a new owner. */
  case TopBranchGiven(branch: Path, owner: SnallianId, at: Millis)
  case TopBranchTakenBack(branch: Path, at: Millis)
  case DirectAsked(question: DirectQuestion, at: Millis)
  case DirectAccepted(question: DirectQuestion, leaf: Leaf, at: Millis)
  /** The one who asked is never told. */
  case DirectDeclined(question: DirectQuestion, at: Millis)
  case DirectClosed(leaf: LeafId, by: SnallianId, at: Millis)
  case DirectOpened(leaf: LeafId, by: SnallianId, at: Millis)

/** Someone asks another Snallian if they can snall each other directly. */
case class DirectQuestion(from: SnallianId, to: SnallianId):
  def reversed: DirectQuestion = DirectQuestion(to, from)

case class TopBranch(owner: SnallianId, since: Millis)

/** The Snallians, clients, invitations and leaves that all changes so far have led to. */
case class Registry(
  snallians: Map[SnallianId, Snallian] = Map.empty,
  inviters: Map[SnallianId, SnallianId] = Map.empty,
  clients: Map[ClientId, Client] = Map.empty,
  joinedAt: Map[ClientId, Millis] = Map.empty,
  openInvites: Map[String, OpenInvite] = Map.empty,
  usedInvites: Map[String, Set[ClientId]] = Map.empty, // only those that let a client in
  topBranches: Map[Path, TopBranch] = Map.empty,       // only those that someone has been given
  leaves: Map[LeafId, Leaf] = Map.empty,
  directQuestions: Set[DirectQuestion] = Set.empty,    // not answered yet
  declinedQuestions: Set[DirectQuestion] = Set.empty,
):
  import Change.*

  def updated(change: Change): Registry = change match
    case LeafCreated(leaf, _) => withLeaf(leaf)
    case LeafMoved(leaf, path, _)  => leaves.get(leaf).fold(this)(l => withLeaf(l.movedTo(path)))
    case DirectClosed(leaf, by, _) => leaves.get(leaf).fold(this)(l => withLeaf(l.closed(by)))
    case DirectOpened(leaf, by, _) => leaves.get(leaf).fold(this)(l => withLeaf(l.opened(by)))
    case InviteCreated(codeHash, inviteFor, at) =>
      copy(openInvites = openInvites + (codeHash -> OpenInvite(inviteFor, at)))
    case SnallianJoined(codeHash, snallian, invitedBy, client, me, joined, at) =>
      copy(
        snallians = snallians + (snallian.id -> snallian),
        inviters = inviters ++ invitedBy.map(snallian.id -> _),
      ).withClient(codeHash, client, at).withLeaf(me).withMember(joined, snallian.id)
    case MemberJoined(codeHash, leaf, snallian, _) =>
      withUsed(codeHash).withMember(Some(leaf), snallian)
    case ClientJoined(codeHash, client, at) => withClient(codeHash, client, at)
    case InviteClosed(codeHash, _)         => copy(openInvites = openInvites - codeHash)
    case TopBranchGiven(branch, owner, at) => copy(topBranches = topBranches + (branch -> TopBranch(owner, at)))
    case TopBranchTakenBack(branch, _)     => copy(topBranches = topBranches - branch)
    case DirectAsked(q, _) => copy(directQuestions = directQuestions + q)
    case DirectAccepted(q, leaf, _) =>
      val both = Set(q, q.reversed)
      copy(directQuestions = directQuestions -- both, declinedQuestions = declinedQuestions -- both).withLeaf(leaf)
    case DirectDeclined(q, _) => copy(directQuestions = directQuestions - q, declinedQuestions = declinedQuestions + q)

  /** An invitation for one person cannot be used again. One for a group is kept, also when it is full. */
  private def withUsed(codeHash: String): Registry = openInvites.get(codeHash) match
    case Some(invite @ OpenInvite(_: InviteFor.Group, _, nbrOfJoined)) =>
      copy(openInvites = openInvites + (codeHash -> invite.copy(nbrOfJoined = nbrOfJoined + 1)))
    case _ => copy(openInvites = openInvites - codeHash)

  private def withLeaf(leaf: Leaf): Registry = copy(leaves = leaves + (leaf.id -> leaf))

  private def withMember(leaf: Option[LeafId], snallian: SnallianId): Registry =
    leaf.flatMap(leaves.get).filterNot(_.members.contains(snallian)).fold(this)(l => withLeaf(l.copy(members = l.members :+ snallian)))

  private def withClient(codeHash: String, client: Client, at: Millis): Registry = withUsed(codeHash).copy(
    clients = clients + (client.id -> client),
    joinedAt = joinedAt + (client.id -> at),
    usedInvites = usedInvites + (codeHash -> (usedInvites.getOrElse(codeHash, Set.empty) + client.id)),
  )

  /** The client that joined with this invitation, if it has this key. */
  def joinedWith(codeHash: String, key: PublicKey): Option[Client] =
    usedInvites.getOrElse(codeHash, Set.empty).flatMap(clients.get).find(_.key == key)

  def isTaken(userId: UserId): Boolean = snallians.values.exists(_.userId == userId)

  /** Also if the leaf was there before, so that an old link never leads to something else. */
  def leafAt(path: Path): Option[Leaf] = leaves.values.find(_.hasBeenAt(path))

  /** In an order that is always the same, and with the paths that this Snallian has to them. */
  def leavesSeenBy(snallian: SnallianId): Seq[Leaf] =
    leaves.values.filter(_.canBeSeenBy(snallian)).map(seenBy(snallian, _)).toSeq.sortBy(_.path.text)

  def seenBy(snallian: SnallianId, leaf: Leaf): Leaf = snallians.get(snallian).fold(leaf)(s => leaf.seenBy(s.userId))

  /** The channel for direct messages between these two. */
  def directLeaf(one: SnallianId, other: SnallianId): Option[Leaf] =
    leaves.values.find(l => l.isDirect && l.members.toSet == Set(one, other))

  /** Those who wait for an answer from this Snallian. */
  def askedBy(snallian: SnallianId): Seq[SnallianId] =
    directQuestions.toSeq.filter(_.to == snallian).map(_.from).sortBy(_.value)

  /** Those who have not said yes to this Snallian. It must not be possible to see who has said no. */
  def hasAsked(snallian: SnallianId): Seq[SnallianId] =
    (directQuestions ++ declinedQuestions).toSeq.filter(_.from == snallian).map(_.to).sortBy(_.value)

  /** The link for a group to join this leaf, with the hash of its code. */
  def groupInvite(leaf: LeafId): Option[(String, OpenInvite)] =
    openInvites.find((_, invite) => invite.inviteFor match
      case InviteFor.Group(_, l, _, _) => l == leaf
      case _                        => false
    )

  def clientsOf(snallian: SnallianId): Seq[ClientId] = clients.values.filter(_.snallian == snallian).map(_.id).toSeq

  /** The links that have been sent by mail to this Snallian, as hashes of their codes. */
  def linksForLost(snallian: SnallianId): Seq[String] =
    openInvites.collect { case (codeHash, OpenInvite(InviteFor.LostClient(`snallian`), _, _)) => codeHash }.toSeq

  /** Where the Snallian can create leaves. */
  def branchesOf(snallian: Snallian): Seq[Path] =
    Tree.home(snallian.userId) +: topBranches.collect { case (branch, TopBranch(owner, _)) if owner == snallian.id => branch }.toSeq.sortBy(_.text)

  def nbrOfLeavesIn(branch: Path): Int = leaves.values.count(_.path.isIn(branch))

  def nbrOfLeavesOwnedBy(snallian: SnallianId): Int = leaves.values.count(_.owner.contains(snallian))
