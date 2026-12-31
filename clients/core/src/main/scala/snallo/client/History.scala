package snallo.client

import language.experimental.safe
import snallo.*

/** The part of a channel that this client has: entries that follow each other without gaps, oldest first.
  *
  * @param askedAfter the client has asked for what comes after this number, and has not got it yet
  */
case class History(entries: Vector[Entry] = Vector.empty, askedAfter: Option[EntryNr] = None):

  def firstNr: Option[EntryNr] = entries.headOption.map(_.nr)
  def lastNr: Option[EntryNr] = entries.lastOption.map(_.nr)

  /** True if there are older entries on the server. */
  def hasEarlier: Boolean = firstNr.exists(_.value > 1)

  /** How many there are to read after this number. A change of an earlier snall is not something new to read. */
  def nbrAfter(nr: EntryNr): Long =
    lastNr.fold(0L)(last => (last.value - nr.value).max(0) - entries.count(e => e.nr.value > nr.value && e.event.isChange))

  /** Together with more entries, or None if there would be a gap in between. New changes of snalls are made in the entries of the snalls. */
  def joinedWith(more: Vector[Entry]): Option[History] =
    if more.isEmpty then Some(this)
    else if entries.isEmpty then Some(copy(entries = more))
    else
      val (first, last) = (entries.head.nr.value, entries.last.nr.value)
      Option.when(more.head.nr.value <= last + 1 && more.last.nr.value >= first - 1):
        val newer = more.filter(_.nr.value > last)
        val all = more.filter(_.nr.value < first) ++ entries ++ newer
        copy(entries = newer.foldLeft(all)((changedSoFar, entry) => EventLog.changed(changedSoFar, entry.event)))
