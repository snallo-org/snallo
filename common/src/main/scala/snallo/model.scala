package snallo

import language.experimental.safe

case class Member(id: MemberId, name: String, invitedBy: Option[MemberId])

case class Channel(id: ChannelId, name: String)

/** What a member has written. The server passes it on without looking inside. */
enum Content:
  case Plain(text: String)

/** Something that has happened in a channel. */
enum Event:
  case Posted(by: MemberId, at: Millis, sendId: SendId, content: Content)

/** A numbered line in an EventLog: an event and its place in the log.
  * A message is referred to by the number of the entry where it was posted.
  */
case class Entry(nr: EntryNr, event: Event)
