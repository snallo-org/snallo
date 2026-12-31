package snallo

import language.experimental.safe

/** Rules that the client checks before sending and the server checks again. */
object Validate:

  def isContentOk(content: Content): Boolean = content match
    case Content.Plain(text) => text.exists(!_.isWhitespace) && text.length <= Protocol.MaxTextLength
    case Content.Deleted(_)  => false

  def isNameOk(name: String): Boolean =
    name.nonEmpty && name == name.trim && name.length <= Protocol.MaxNameLength && !name.exists(_.isControl)

  /** Stricter than the standard. Nothing that has a meaning in SMTP or in the head of a mail gets through. */
  def isMailAddress(text: String): Boolean =
    text.length <= 254 && text.matches("[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]{1,64}@[A-Za-z0-9-]+(\\.[A-Za-z0-9-]+)+")

  def isSendIdOk(sendId: SendId): Boolean =
    sendId.value.nonEmpty && sendId.value.length <= Protocol.MaxSendIdLength
