package snallo

import language.experimental.safe

/** Everything that has happened in one leaf, oldest first. Each leaf has its own log.
  *
  * When a snall is edited or deleted, the new entry comes last, and the entry of the snall gets the new content. What it said before
  * is then nowhere in the log, so nobody can be sent it by mistake. It is only in the file, until it is purged.
  */
case class EventLog(entries: Vector[Entry] = Vector.empty):

  def lastNr: EntryNr = EntryNr(entries.size)

  /** The log with one more event, and the new entry. */
  def add(event: Event): (EventLog, Entry) =
    val entry = Entry(EntryNr(entries.size + 1), event)
    (EventLog(EventLog.changed(entries, event) :+ entry), entry)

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

  /** The snall that was sent in this entry, if there is one. */
  def snall(nr: EntryNr): Option[Event.Snalled] =
    entries.find(_.nr == nr).map(_.event).collect { case snalled: Event.Snalled => snalled }

  /** The entry where this Snallian already has sent a snall with this `sendId`, if any. */
  def findSnall(by: SnallianId, sendId: SendId): Option[Entry] =
    entries.reverseIterator.find: entry =>
      entry.event match
        case Event.Snalled(b, _, s, _, _) => b == by && s == sendId
        case _                            => false

  def hasSnallBy(snallian: SnallianId): Boolean =
    entries.reverseIterator.exists: entry =>
      entry.event match
        case Event.Snalled(by, _, _, _, _) => by == snallian
        case _                             => false

  /** Everyone who has written something. */
  def writers: Set[SnallianId] =
    entries.map(_.event).collect { case Event.Snalled(by, _, _, _, _) => by }.toSet

object EventLog:
  /** The log from entries as they are in the file, where each of them says what it said when it was written. */
  def fromFile(entries: Vector[Entry]): EventLog =
    EventLog(entries.foldLeft(entries)((changedSoFar, entry) => changed(changedSoFar, entry.event)))

  /** The entries of a file, without what snalls said before they were edited or deleted at this time or earlier. Each such text is
    * replaced by the one that came after it, so `fromFile` gives the same log as before.
    */
  def purged(entries: Vector[Entry], until: Millis): Vector[Entry] =
    entries.foldLeft(Vector.empty[Entry]): (earlier, entry) =>
      (if isChangeUntil(until)(entry) then changed(earlier, entry.event) else earlier) :+ entry

  /** If a snall was edited or deleted in this entry, at this time or earlier. */
  def isChangeUntil(until: Millis)(entry: Entry): Boolean = entry.event match
    case Event.Edited(_, at, _, _) => at.value <= until.value
    case Event.Deleted(_, at, _)   => at.value <= until.value
    case _                         => false

  /** The entries after an event. It only makes a difference if the event is about an earlier snall. */
  def changed(entries: Vector[Entry], event: Event): Vector[Entry] = event match
    case Event.Edited(_, at, snall, content) => replaced(entries, snall, content, Some(at))
    case Event.Deleted(_, at, snall)         => replaced(entries, snall, Content.Deleted(at), None)
    case _                                   => entries

  /** Also in the entries for earlier edits, which would otherwise still have an old text. */
  private def replaced(entries: Vector[Entry], snall: EntryNr, content: Content, editedAt: Option[Millis]): Vector[Entry] =
    entries.map: entry =>
      entry.event match
        case s: Event.Snalled if entry.nr == snall => Entry(entry.nr, Event.Snalled(s.by, s.at, s.sendId, content, editedAt))
        case e: Event.Edited if e.snall == snall   => Entry(entry.nr, Event.Edited(e.by, e.at, snall, content))
        case _                                     => entry
