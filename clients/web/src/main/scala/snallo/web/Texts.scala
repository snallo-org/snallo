package snallo.web

import snallo.{Protocol, Reason}
import snallo.client.{Link, Notice}

/** Everything the web client says, gathered here so that it is easy to improve or translate. */
object Texts:
  val Welcome      = "Welcome to snallo"
  val Join         = "Join"
  val JoinHow      = "You have been invited. The link works once, and then snallo remembers you in this web browser, without a password."
  val JoinWhere    = "Did the link open inside another app? Then open it in your usual web browser before you join."
  val EarlyVersion = "This is an early test version. Messages are not end-to-end encrypted: whoever runs the server can read them."

  val NeedInvitation    = "You need an invitation"
  val NeedInvitationHow = "Ask someone who uses snallo to send you a link, and open it in this web browser."
  val Starting          = "Starting…"
  val Joining           = "Joining…"
  val CannotSave        = "snallo cannot be used here"
  val CannotSaveHow     = "This web browser does not let snallo save the key it needs. Try an ordinary window instead of a private one, or another web browser."
  val TryAgain          = "Try again"

  def refused(reason: Reason): (String, String) = reason match
    case Reason.BadInvite    => ("This link cannot be used", "It has already been used, it is too old, or it is not complete. Ask for a new one.")
    case Reason.WrongVersion => ("There is a new version of snallo", "Load the page again to get it.")
    case _                   => ("snallo does not recognize this device", "Ask for a new link, and open it in this web browser.")

  def status(link: Link): String = link match
    case Link.Online     => "Connected"
    case _: Link.Offline => "Not connected. Trying again soon."
    case _               => "Connecting…"

  val Members       = "Members"
  val BackToChat    = "Back"
  val You           = "you"
  val AddDevice     = "Add device"
  val InviteSomeone = "Invite someone"
  val NameOfNew     = "Name"
  val CreateLink    = "Create link"

  def linkFor(name: String)    = s"Link for $name"
  def linkHow(name: String)    = s"Send it only to $name. It works once, within ${Protocol.InviteDays} days, and whoever opens it first gets in as $name. It is not shown again."
  val Copy   = "Copy"
  val Copied = "Copied"
  val Share  = "Share"
  val Close  = "Close"

  def notice(notice: Notice): String = notice match
    case Notice.LinkNotUsed => "You are already a member on this device, so the link was not used. It still works for the person it is meant for."
    case Notice.NotDone(Reason.NotAllowed) => "You are not allowed to do that."
    case Notice.NoAnswer                   => "The connection was lost before the link was ready. Try again when you are connected."
    case Notice.NotDone(_)                 => "That did not work."

  def tooLong(nbrOfCharacters: Int) = s"$nbrOfCharacters characters too long"
  val Earlier      = "Show earlier messages"
  val NoMessages   = "No messages yet. Write the first one!"
  val NewMessages  = "New messages ↓"
  val WriteMessage = "Write a message"
  val Send         = "Send"
  val Sending      = "Sending…"
  val WaitsForConnection = "Will be sent when you are connected"
  val NotSent      = "Not sent"
  val Remove       = "Remove"
  val Unknown      = "Unknown"
