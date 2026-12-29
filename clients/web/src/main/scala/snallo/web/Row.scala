package snallo.web

import snallo.*
import snallo.client.{ClientState, Outgoing}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** Something that is shown in a channel, from the top and down. */
enum Row:
  case Day(date: String)
  /** @param isFirst if the previous snall is from someone else, or from another day */
  case Written(nr: EntryNr, by: String, isOwn: Boolean, isFirst: Boolean, time: String, text: String)
  case Waiting(outgoing: Outgoing, isOnline: Boolean)

  /** The same for as long as the row is shown, and different for all rows. */
  def key: String = this match
    case Day(date)              => s"day $date"
    case Written(nr, _, _, _, _, _) => s"nr ${nr.value}"
    case Waiting(outgoing, _)   => s"waiting ${outgoing.sendId.value}"

object Row:
  def all(state: ClientState, channel: ChannelId, language: Language): Vector[Row] =
    val rows = Vector.newBuilder[Row]
    var previous = Option.empty[(String, SnallianId)]
    for case Entry(nr, Event.Snalled(by, at, _, Content.Plain(text))) <- state.history(channel).entries do
      val date = new js.Date(at.value.toDouble)
      val day = dayFormats(language).format(date).asInstanceOf[String]
      if !previous.exists(_._1 == day) then rows += Day(day)
      val name = state.snallian(by).fold(language.texts.unknown)(_.name)
      rows += Written(nr, name, state.me.contains(by), !previous.contains((day, by)), timeFormat.format(date).asInstanceOf[String], text)
      previous = Some((day, by))
    rows ++= state.outbox.filter(_.channel == channel).map(Waiting(_, state.isOnline))
    rows.result()

  // Dates have words, so they follow the language. The clock is the one that the web browser is used to.
  private val dayFormats: Map[Language, js.Dynamic] =
    val options = js.Dynamic.literal(weekday = "long", day = "numeric", month = "long", year = "numeric")
    Language.values.map(l => l -> format(Seq(l.variant(Settings.preferred)), options)).toMap
  private val timeFormat = format(Settings.preferred, js.Dynamic.literal(hour = "2-digit", minute = "2-digit"))
  private def format(languages: Seq[String], options: js.Object): js.Dynamic =
    js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(languages.toJSArray, options)
