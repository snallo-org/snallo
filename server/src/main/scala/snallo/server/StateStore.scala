package snallo.server

import snallo.*
import snallo.Json.{ReadWriter, given}

/** Saves what the core wants to have saved, and restores the state when the server starts. */
class StateStore(store: EventStore):
  import StateStore.given

  private val registryLog = "registry"
  private def channelLog(id: ChannelId): String = s"channel-${id.value}"

  /** Left says what is wrong with the files. */
  def load(): Either[String, State] =
    for
      changes <- store.readAll[Change](registryLog)
      registry = changes.foldLeft(Registry())(_.updated(_))
      logs    <- EventStore.allOrFirstProblem(registry.channels.keys.toVector.map(id => loadChannel(id).map(id -> _)))
    yield State(registry, logs.toMap)

  private def loadChannel(id: ChannelId): Either[String, EventLog] =
    for
      entries <- store.readAll[Entry](channelLog(id))
      _       <- Either.cond(isInOrder(entries), (), s"The entries of ${channelLog(id)} are not numbered 1, 2, 3 and so on.")
    yield EventLog(entries)

  private def isInOrder(entries: Vector[Entry]): Boolean =
    entries.zipWithIndex.forall((entry, i) => entry.nr == EntryNr(i + 1))

  def save(change: Change): Unit = store.append(registryLog, change)

  def save(channel: ChannelId, entry: Entry): Unit = store.append(channelLog(channel), entry)

/** How changes are written on disk. As in the protocol, names in the code are names in the files. */
object StateStore:
  given ReadWriter[Device]    = ReadWriter.derived
  given ReadWriter[InviteFor] = ReadWriter.derived
  given ReadWriter[Change]    = ReadWriter.derived
