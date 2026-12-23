package snallo

import upickle.core.TraceVisitor.TraceException

/** How the data model and the protocol are written as JSON. Names in the code are names in the JSON:
  * renaming a case or a field changes the protocol. The tests compare with the examples in PROTOCOL.md.
  */
object Json extends upickle.AttributeTagged:

  override def tagName: String = "type"

  private def text(w: Wrapped[String]): ReadWriter[w.Type] = readwriter[String].bimap(_.value, w(_))
  private def number(w: Wrapped[Long]): ReadWriter[w.Type] = readwriter[Long].bimap(_.value, w(_))

  given ReadWriter[MemberId]   = text(MemberId)
  given ReadWriter[DeviceId]   = text(DeviceId)
  given ReadWriter[ChannelId]  = text(ChannelId)
  given ReadWriter[InviteCode] = text(InviteCode)
  given ReadWriter[PublicKey]  = text(PublicKey)
  given ReadWriter[Challenge]  = text(Challenge)
  given ReadWriter[Signature]  = text(Signature)
  given ReadWriter[SendId]     = text(SendId)
  given ReadWriter[EntryNr]    = number(EntryNr)
  given ReadWriter[Millis]     = number(Millis)

  given ReadWriter[Member]   = ReadWriter.derived
  given ReadWriter[Channel]  = ReadWriter.derived
  given ReadWriter[Content]  = ReadWriter.derived
  given ReadWriter[Event]    = ReadWriter.derived
  given ReadWriter[Entry]    = ReadWriter.derived
  given ReadWriter[Reason]   = ReadWriter.derived
  given ReadWriter[ToServer] = ReadWriter.derived
  given ReadWriter[ToClient] = ReadWriter.derived

  def encode[A: Writer](a: A): String = write(a)

  /** None if the text is not a valid A, for example a message type from a newer version. */
  def decode[A: Reader](json: String): Option[A] =
    try Some(read[A](json)).filterNot(hasNull)
    catch case _: TraceException => None // uPickle wraps everything that can be wrong with the text in this

  /** uPickle reads a JSON null as a Scala null for any type, so we have to look for it ourselves. */
  private def hasNull(a: Any): Boolean = a match
    case null            => true
    case xs: Iterable[?] => xs.exists(hasNull)
    case p: Product      => p.productIterator.exists(hasNull)
    case _               => false
