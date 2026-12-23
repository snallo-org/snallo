package snallo

/** Everything that has happened in a channel, oldest first. The numbers of the entries are 1, 2, 3 and so on. */
case class ChannelLog(entries: Vector[Entry] = Vector.empty):

  def lastNr: EntryNr = EntryNr(entries.size)

  /** The log with one more event, and the new entry. */
  def add(event: Event): (ChannelLog, Entry) =
    val entry = Entry(EntryNr(entries.size + 1), event)
    (ChannelLog(entries :+ entry), entry)

  /** The newest entries. */
  def latest(maxNbrOfItems: Int): Vector[Entry] =
    entries.takeRight(limited(maxNbrOfItems))

  /** The entries that follow directly after `nr`: what a client has missed if `nr` is the last it has seen. */
  def after(nr: EntryNr, maxNbrOfItems: Int): Vector[Entry] =
    entries.drop(position(nr.value)).take(limited(maxNbrOfItems))

  /** The entries that come directly before `nr`, for scrolling back. */
  def before(nr: EntryNr, maxNbrOfItems: Int): Vector[Entry] =
    entries.take(position(nr.value.max(1) - 1)).takeRight(limited(maxNbrOfItems))

  private def position(nr: Long): Int = nr.max(0).min(entries.size).toInt

  private def limited(maxNbrOfItems: Int): Int = maxNbrOfItems.max(0).min(Protocol.MaxNbrOfItems)

  /** The entry where this member already has posted with this `sendId`, if any. */
  def findPosted(by: MemberId, sendId: SendId): Option[Entry] =
    entries.reverseIterator.find: entry =>
      entry.event match
        case Event.Posted(b, _, s, _) => b == by && s == sendId
