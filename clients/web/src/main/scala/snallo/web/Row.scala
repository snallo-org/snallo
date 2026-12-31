package snallo.web

import snallo.*
import snallo.client.{ClientState, Outgoing}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** Something that is shown in a channel, from the top and down. */
enum Row:
  case Day(date: String)
  /** @param isFirst if the previous snall is from someone else, or from another day
    * @param text    none if it has been deleted
    */
  case Written(nr: EntryNr, by: String, isOwn: Boolean, isFirst: Boolean, time: String, text: Option[String], isEdited: Boolean)
  /** Something that has happened to the channel. */
  case Note(nr: EntryNr, text: String)
  case Waiting(outgoing: Outgoing, isOnline: Boolean)

  /** The same for as long as the row is shown, and different for all rows. */
  def key: String = this match
    case Day(date)              => s"day $date"
    case w: Written             => s"nr ${w.nr.value}"
    case Note(nr, _)            => s"nr ${nr.value}"
    case Waiting(outgoing, _)   => s"waiting ${outgoing.sendId.value}"

object Row:
  def all(state: ClientState, leaf: LeafId, language: Language): Vector[Row] =
    val rows = Vector.newBuilder[Row]
    var (previousDay, previousBy) = ("", Option.empty[SnallianId])
    for Entry(nr, event) <- state.history(leaf).entries if !event.isChange do
      val (by, at) = event match
        case Event.Snalled(by, at, _, _, _) => (by, at)
        case Event.Moved(by, at, _, _)   => (by, at)
        case Event.SaidYes(by, at)       => (by, at)
        case Event.Edited(by, at, _, _)  => (by, at)
        case Event.Deleted(by, at, _)    => (by, at)
      val date = new js.Date(at.value.toDouble)
      val day = dayFormats(language).format(date).asInstanceOf[String]
      val time = timeFormat.format(date).asInstanceOf[String]
      val name = state.snallian(by).fold(language.texts.unknown)(_.name)
      if previousDay != day then
        rows += Day(day)
        previousBy = None
      event match
        case Event.Snalled(_, _, _, content, editedAt) =>
          rows += Written(nr, name, state.me.contains(by), !previousBy.contains(by), time, content.textIfAny, editedAt.isDefined)
          previousBy = Some(by)
        case Event.Moved(_, _, from, to) =>
          rows += Note(nr, s"$time ${language.texts.moved(name, from, to)}")
          previousBy = None
        case _: Event.SaidYes =>
          rows += Note(nr, s"$time ${language.texts.saidYes(name)}")
          previousBy = None
        case _: (Event.Edited | Event.Deleted) => () // seen in the snall itself
      previousDay = day
    rows ++= state.outbox.filter(_.leaf == leaf).map(Waiting(_, state.isOnline))
    rows.result()

  // Dates have words, so they follow the language. The clock is the one that the web browser is used to.
  private val dayFormats: Map[Language, js.Dynamic] =
    val options = js.Dynamic.literal(weekday = "long", day = "numeric", month = "long", year = "numeric")
    Language.values.map(l => l -> format(Seq(l.variant(Settings.preferred)), options)).toMap
  private val timeFormat = format(Settings.preferred, js.Dynamic.literal(hour = "2-digit", minute = "2-digit"))
  private def format(languages: Seq[String], options: js.Object): js.Dynamic =
    js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(languages.toJSArray, options)
