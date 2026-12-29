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
  channels: Vector[Channel] = Vector.empty,
  histories: Map[ChannelId, History] = Map.empty,
  outbox: Vector[Outgoing] = Vector.empty,
  isInviting: Boolean = false, // waiting for the server to create an invitation
  invitation: Option[Invitation] = None,
  notice: Option[Notice] = None,
):
  def isOnline: Boolean = link == Link.Online

  def snallian(id: SnallianId): Option[Snallian] = snallians.find(_.id == id)

  /** The same rule as in the server: in alpha, an admin is a Snallian who was not invited by another Snallian. */
  def isAdmin: Boolean = me.flatMap(snallian).exists(_.invitedBy.isEmpty)

  def history(channel: ChannelId): History = histories.getOrElse(channel, History())

/** May this client use snallo? */
enum Access:
  case Starting
  case NoInvitation
  /** The link has been opened, but the person has not said yes yet. */
  case Invited(code: InviteCode)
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
case class Outgoing(channel: ChannelId, sendId: SendId, content: Content, problem: Option[Reason] = None)

/** An invitation that this Snallian has just created, to be passed on. */
case class Invitation(name: String, code: InviteCode)

/** Something to tell the user once. */
enum Notice:
  case LinkNotUsed
  case NotDone(reason: Reason)
  /** The connection was lost before the server answered a request for an invitation. */
  case NoAnswer
