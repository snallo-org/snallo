package snallo.server

import language.experimental.safe
import snallo.*

case class Client(id: ClientId, snallian: SnallianId, key: PublicKey)

/** What an invitation is for. */
enum InviteFor:
  case NewSnallian(name: String, invitedBy: Option[SnallianId])
  case NewClient(snallian: SnallianId)

/** An invitation that has not been used, and when it was created. */
case class OpenInvite(inviteFor: InviteFor, at: Millis):
  def isTooOld(now: Millis): Boolean = now.value - at.value > Protocol.InviteDays * 24L * 60 * 60 * 1000

/** Something that has changed among Snallians, clients, invitations and channels. This is what is stored on disk.
  * The code of an invitation is never stored, only a hash of it.
  */
enum Change:
  case ChannelCreated(channel: Channel, at: Millis)
  case InviteCreated(codeHash: String, inviteFor: InviteFor, at: Millis)
  case SnallianJoined(codeHash: String, snallian: Snallian, client: Client, at: Millis)
  case ClientJoined(codeHash: String, client: Client, at: Millis)

/** The Snallians, clients, invitations and channels that all changes so far have led to. */
case class Registry(
  snallians: Map[SnallianId, Snallian] = Map.empty,
  clients: Map[ClientId, Client] = Map.empty,
  openInvites: Map[String, OpenInvite] = Map.empty,
  usedInvites: Map[String, ClientId] = Map.empty,
  channels: Map[ChannelId, Channel] = Map.empty,
):
  import Change.*

  def updated(change: Change): Registry = change match
    case ChannelCreated(channel, _) =>
      copy(channels = channels + (channel.id -> channel))
    case InviteCreated(codeHash, inviteFor, at) =>
      copy(openInvites = openInvites + (codeHash -> OpenInvite(inviteFor, at)))
    case SnallianJoined(codeHash, snallian, client, _) =>
      copy(
        snallians = snallians + (snallian.id -> snallian),
        clients = clients + (client.id -> client),
        openInvites = openInvites - codeHash,
        usedInvites = usedInvites + (codeHash -> client.id),
      )
    case ClientJoined(codeHash, client, _) =>
      copy(
        clients = clients + (client.id -> client),
        openInvites = openInvites - codeHash,
        usedInvites = usedInvites + (codeHash -> client.id),
      )

  /** The client that joined with this invitation, if it has this key. */
  def joinedWith(codeHash: String, key: PublicKey): Option[Client] =
    usedInvites.get(codeHash).flatMap(clients.get).filter(_.key == key)

  /** In alpha, an admin is a Snallian who was invited by someone running a command on the server. */
  def isAdmin(snallian: SnallianId): Boolean = snallians.get(snallian).exists(_.invitedBy.isEmpty)
