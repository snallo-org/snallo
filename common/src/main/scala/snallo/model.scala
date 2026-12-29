package snallo

import language.experimental.safe

/** Someone who uses snallo. A member is a Snallian who takes part in a channel. In alpha there is one channel,
  * and all Snallians are members of it.
  */
case class Snallian(id: SnallianId, name: String, invitedBy: Option[SnallianId])

case class Channel(id: ChannelId, name: String)

/** What a Snallian has written. The server passes it on without looking inside. */
enum Content:
  case Plain(text: String)

/** Something that has happened in a channel. */
enum Event:
  /** A snall, which is what a message on snallo is called. */
  case Snalled(by: SnallianId, at: Millis, sendId: SendId, content: Content)

/** A numbered line in an EventLog: an event and its place in the log.
  * A snall is referred to by the number of the entry where it was sent.
  */
case class Entry(nr: EntryNr, event: Event)
