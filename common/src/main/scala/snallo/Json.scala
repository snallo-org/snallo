package snallo

import upickle.core.TraceVisitor.TraceException

/** How the data model and the protocol are written as JSON. Names in the code are names in the JSON:
  * renaming a case or a field changes the protocol. The tests compare with the examples in PROTOCOL.md.
  */
object Json extends upickle.AttributeTagged:

  override def tagName: String = "type"

  private def text(w: Wrapped[String]): ReadWriter[w.Type] = readwriter[String].bimap(_.value, w(_))
  private def number(w: Wrapped[Long]): ReadWriter[w.Type] = readwriter[Long].bimap(_.value, w(_))

  given ReadWriter[SnallianId] = text(SnallianId)
  given ReadWriter[ClientId]   = text(ClientId)
  given ReadWriter[LeafId]     = text(LeafId)
  given ReadWriter[UserId]     = text(UserId)
  given ReadWriter[InviteCode] = text(InviteCode)
  given ReadWriter[PublicKey]  = text(PublicKey)
  given ReadWriter[Challenge]  = text(Challenge)
  given ReadWriter[Signature]  = text(Signature)
  given ReadWriter[SendId]     = text(SendId)
  given ReadWriter[EntryNr]    = number(EntryNr)
  given ReadWriter[Millis]     = number(Millis)

  given ReadWriter[Path] = readwriter[String].bimap(_.text, text => Path.read(text).getOrElse(throw upickle.core.Abort("not a path")))

  given ReadWriter[Snallian] = ReadWriter.derived
  given ReadWriter[Profile]  = ReadWriter.derived
  given ReadWriter[LeafType] = ReadWriter.derived
  given ReadWriter[Leaf]     = ReadWriter.derived
  given ReadWriter[Bookmark] = ReadWriter.derived
  given ReadWriter[GroupInvite] = ReadWriter.derived
  given ReadWriter[Content]  = ReadWriter.derived
  given ReadWriter[Event]    = ReadWriter.derived
  given ReadWriter[Entry]    = ReadWriter.derived
  given ReadWriter[Reason]   = ReadWriter.derived
  given ReadWriter[InviteInfo] = ReadWriter.derived
  given ReadWriter[ToServer] = ReadWriter.derived
  given ReadWriter[ToClient] = ReadWriter.derived

  def encode[A: Writer](a: A): String = write(a)

  /** None if the text is not a valid A, for example a message type from a newer version. */
  def decode[A: Reader](json: String): Option[A] =
    if isTooDeep(json) then None
    else
      try Some(read[A](json)).filterNot(hasNull)
      catch case _: TraceException => None // uPickle wraps everything that can be wrong with the text in this

  /** Far more than any message needs. */
  private val MaxDepth = 20

  /** uPickle calls itself for each level, so a stranger could use up the stack, which would stop the whole server. */
  private def isTooDeep(json: String): Boolean =
    var (depth, deepest, i) = (0, 0, 0)
    var isInText = false
    while i < json.length do
      json.charAt(i) match
        case '\\' if isInText => i += 1 // skip the next character, which may be a quotation mark
        case '"'                    => isInText = !isInText
        case '[' | '{' if !isInText => depth += 1; deepest = deepest.max(depth)
        case ']' | '}' if !isInText => depth -= 1
        case _                      => ()
      i += 1
    deepest > MaxDepth

  /** uPickle reads a JSON null as a Scala null for any type, so we have to look for it ourselves. */
  private def hasNull(a: Any): Boolean = a match
    case null            => true
    case xs: Iterable[?] => xs.exists(hasNull)
    case p: Product      => p.productIterator.exists(hasNull)
    case _               => false
