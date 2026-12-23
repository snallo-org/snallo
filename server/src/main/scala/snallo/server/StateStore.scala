package snallo.server

import snallo.*
import snallo.Json.{ReadWriter, given}

/** Saves what the core wants to have saved, and restores the state when the server starts. */
class StateStore(store: EventStore):
  import StateStore.given

  private val registryLog = "registry"
  private def channelLog(id: ChannelId): String = s"channel-${id.value}"

  def load(): State =
    val registry = store.readAll[Change](registryLog).foldLeft(Registry())(_.updated(_))
    State(registry, logs = registry.channels.keys.map(id => id -> loadChannel(id)).toMap)

  private def loadChannel(id: ChannelId): EventLog =
    val entries = store.readAll[Entry](channelLog(id))
    val isInOrder = entries.zipWithIndex.forall((entry, i) => entry.nr == EntryNr(i + 1))
    if !isInOrder then throw StoreError(s"The entries of ${channelLog(id)} are not numbered 1, 2, 3 and so on.")
    EventLog(entries)

  def save(change: Change): Unit = store.append(registryLog, change)

  def save(channel: ChannelId, entry: Entry): Unit = store.append(channelLog(channel), entry)

/** How changes are written on disk. As in the protocol, names in the code are names in the files. */
object StateStore:
  given ReadWriter[Device]    = ReadWriter.derived
  given ReadWriter[InviteFor] = ReadWriter.derived
  given ReadWriter[Change]    = ReadWriter.derived
