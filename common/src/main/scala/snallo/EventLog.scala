package snallo

import language.experimental.safe

/** Everything that has happened in one leaf, oldest first. Each leaf has its own log. */
case class EventLog(entries: Vector[Entry] = Vector.empty):

  def lastNr: EntryNr = EntryNr(entries.size)

  /** The log with one more event, and the new entry. */
  def add(event: Event): (EventLog, Entry) =
    val entry = Entry(EntryNr(entries.size + 1), event)
    (EventLog(entries :+ entry), entry)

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

  /** The entry where this Snallian already has sent a snall with this `sendId`, if any. */
  def findSnall(by: SnallianId, sendId: SendId): Option[Entry] =
    entries.reverseIterator.find: entry =>
      entry.event match
        case Event.Snalled(b, _, s, _) => b == by && s == sendId
        case _                         => false

  def hasSnallBy(snallian: SnallianId): Boolean =
    entries.reverseIterator.exists: entry =>
      entry.event match
        case Event.Snalled(by, _, _, _) => by == snallian
        case _                          => false

  /** Everyone who has written something. */
  def writers: Set[SnallianId] =
    entries.map(_.event).collect { case Event.Snalled(by, _, _, _) => by }.toSet
