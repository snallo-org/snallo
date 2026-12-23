package snallo

/** Everything that has happened in a channel, oldest first. The numbers of the entries are 1, 2, 3 and so on. */
case class ChannelLog(entries: Vector[Entry] = Vector.empty):

  def lastNr: EntryNr = EntryNr(entries.size)

  /** The log with one more event, and the new entry. */
  def add(event: Event): (ChannelLog, Entry) =
    val entry = Entry(EntryNr(entries.size + 1), event)
    (ChannelLog(entries :+ entry), entry)

  /** What a client that has seen entries up to and including `nr` has missed. */
  def after(nr: EntryNr): Vector[Entry] =
    entries.drop(nr.value.max(0).min(entries.size).toInt)

  /** The entry where this member already has posted with this `sendId`, if any. */
  def findPosted(by: MemberId, sendId: SendId): Option[Entry] =
    entries.reverseIterator.find: entry =>
      entry.event match
        case Event.Posted(b, _, s, _) => b == by && s == sendId
