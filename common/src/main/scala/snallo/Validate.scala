package snallo

import language.experimental.safe

/** Rules that the client checks before sending and the server checks again. */
object Validate:

  def isContentOk(content: Content): Boolean = content match
    case Content.Plain(text) => text.exists(!_.isWhitespace) && text.length <= Protocol.MaxTextLength

  def isNameOk(name: String): Boolean =
    name.nonEmpty && name == name.trim && name.length <= Protocol.MaxNameLength && !name.exists(_.isControl)

  def isSendIdOk(sendId: SendId): Boolean =
    sendId.value.nonEmpty && sendId.value.length <= Protocol.MaxSendIdLength
