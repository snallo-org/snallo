package snallo.server

import snallo.*
import snallo.Json.{ReadWriter, given}

/** Saves what the core wants to have saved, and restores the state when the server starts. */
class StateStore(store: EventStore):
  import StateStore.{registryAfter, registryLog, given}

  private val bookmarkLog = "bookmarks"
  private val mailLog = "mails"
  private def leafLog(id: LeafId): String = s"leaf-${id.value}"

  /** Left says what is wrong with the files. */
  def load(): Either[String, State] =
    for
      changes <- store.readAll[Change](registryLog)
      registry = registryAfter(changes)
      logs    <- EventStore.allOrFirstProblem(registry.leaves.keys.toVector.map(id => loadLog(id).map(id -> _)))
      moved   <- store.readAll[BookmarkMoved](bookmarkLog)
      mails   <- store.readAll[MailAddress](mailLog)
    yield moved.foldLeft(State(registry, logs.toMap, mails = mails.map(m => m.snallian -> m.address).toMap))(withBookmark)

  /** Never further than what there is to read, which could be less than before if a file has been restored. */
  private def withBookmark(state: State, moved: BookmarkMoved): State = state.logs.get(moved.leaf) match
    case Some(log) => state.withBookmark(moved.copy(nr = EntryNr(moved.nr.value.min(log.lastNr.value))))
    case None      => state

  private def loadLog(id: LeafId): Either[String, EventLog] =
    for
      entries <- store.readAll[Entry](leafLog(id))
      _       <- Either.cond(isInOrder(entries), (), s"The entries of ${leafLog(id)} are not numbered 1, 2, 3 and so on.")
    yield EventLog.fromFile(entries)

  private def isInOrder(entries: Vector[Entry]): Boolean =
    entries.zipWithIndex.forall((entry, i) => entry.nr == EntryNr(i + 1))

  def save(change: Change): Unit = store.append(registryLog, change)

  def save(leaf: LeafId, entry: Entry): Unit = store.append(leafLog(leaf), entry)

  def save(moved: BookmarkMoved): Unit = store.append(bookmarkLog, moved)

  /** Removes what snalls said before they were edited or deleted at this time or earlier. Nothing changes in the state, where it
    * already is gone.
    */
  def purge(logs: Map[LeafId, EventLog], until: Millis): Unit =
    for (id, log) <- logs if log.entries.exists(EventLog.isChangeUntil(until)) do
      val entries = store.readAll[Entry](leafLog(id)).fold(problem => throw IllegalStateException(problem), identity)
      val purged = EventLog.purged(entries, until)
      if purged != entries then store.replaceAll(leafLog(id), purged)

  /** Not added to a log, since an address that has been removed should be gone. */
  def save(mails: Seq[MailAddress]): Unit = store.replaceAll(mailLog, mails)

/** How changes are written on disk. As in the protocol, names in the code are names in the files. */
object StateStore:
  private val registryLog = "registry"

  private def registryAfter(changes: Vector[Change]): Registry = changes.foldLeft(Registry())(_.updated(_))

  /** The registry as it is now, also while a server is running. It changes nothing. */
  def peekRegistry(dir: java.nio.file.Path): Either[String, Registry] =
    EventStore.peek[Change](dir, registryLog).map(registryAfter)

  given ReadWriter[Client]    = ReadWriter.derived
  given ReadWriter[InviteFor] = ReadWriter.derived
  given ReadWriter[DirectQuestion] = ReadWriter.derived
  given ReadWriter[Change]    = ReadWriter.derived
  given ReadWriter[BookmarkMoved] = ReadWriter.derived
  given ReadWriter[MailAddress] = ReadWriter.derived
