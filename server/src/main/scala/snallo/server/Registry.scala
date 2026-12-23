package snallo.server

import language.experimental.safe
import snallo.*

case class Device(id: DeviceId, member: MemberId, key: PublicKey)

/** What an invitation is for. */
enum InviteFor:
  case NewMember(name: String, invitedBy: Option[MemberId])
  case NewDevice(member: MemberId)

/** An invitation that has not been used, and when it was created. */
case class OpenInvite(inviteFor: InviteFor, at: Millis):
  def isTooOld(now: Millis): Boolean = now.value - at.value > Protocol.InviteDays * 24L * 60 * 60 * 1000

/** Something that has changed among members, devices, invitations and channels. This is what is stored on disk.
  * The code of an invitation is never stored, only a hash of it.
  */
enum Change:
  case ChannelCreated(channel: Channel, at: Millis)
  case InviteCreated(codeHash: String, inviteFor: InviteFor, at: Millis)
  case MemberJoined(codeHash: String, member: Member, device: Device, at: Millis)
  case DeviceJoined(codeHash: String, device: Device, at: Millis)

/** The members, devices, invitations and channels that all changes so far have led to. */
case class Registry(
  members: Map[MemberId, Member] = Map.empty,
  devices: Map[DeviceId, Device] = Map.empty,
  openInvites: Map[String, OpenInvite] = Map.empty,
  usedInvites: Map[String, DeviceId] = Map.empty,
  channels: Map[ChannelId, Channel] = Map.empty,
):
  import Change.*

  def updated(change: Change): Registry = change match
    case ChannelCreated(channel, _) =>
      copy(channels = channels + (channel.id -> channel))
    case InviteCreated(codeHash, inviteFor, at) =>
      copy(openInvites = openInvites + (codeHash -> OpenInvite(inviteFor, at)))
    case MemberJoined(codeHash, member, device, _) =>
      copy(
        members = members + (member.id -> member),
        devices = devices + (device.id -> device),
        openInvites = openInvites - codeHash,
        usedInvites = usedInvites + (codeHash -> device.id),
      )
    case DeviceJoined(codeHash, device, _) =>
      copy(
        devices = devices + (device.id -> device),
        openInvites = openInvites - codeHash,
        usedInvites = usedInvites + (codeHash -> device.id),
      )

  /** The device that joined with this invitation, if it has this key. */
  def joinedWith(codeHash: String, key: PublicKey): Option[Device] =
    usedInvites.get(codeHash).flatMap(devices.get).filter(_.key == key)

  /** In alpha, an admin is a member who was invited by someone running a command on the server. */
  def isAdmin(member: MemberId): Boolean = members.get(member).exists(_.invitedBy.isEmpty)
