package snallo

/** Rules that the client checks before sending and the server checks again. */
object Checks:

  def isValid(content: Content): Boolean = content match
    case Content.Plain(text) => text.exists(!_.isWhitespace) && text.length <= Protocol.MaxTextLength

  def isValidName(name: String): Boolean =
    name.nonEmpty && name == name.trim && name.length <= Protocol.MaxNameLength && !name.exists(_.isControl)
