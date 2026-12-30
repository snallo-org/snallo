package snallo.web

import snallo.*
import snallo.client.{ClientState, Direct, Input}
import com.raquo.laminar.api.L.{Input as _, *}

/** How two Snallians agree to snall each other directly. */
class DirectMessages(state: Signal[ClientState], texts: Texts, tell: Input => Unit):
  private val isOnline = state.map(_.isOnline).distinct

  /** Someone that the user may want to ask. It is not done at once, since it cannot be undone and the other one is told. */
  private val candidate = Var(Option.empty[Snallian])

  val dialog: Signal[Option[HtmlElement]] = candidate.signal.distinct.map(_.map(newDialog))

  private def newDialog(other: Snallian): HtmlElement =
    val title = texts.askDirect(other.name)
    def close(): Unit = candidate.set(None)
    Dialog(Val(title), () => close(),
      h2(title),
      p(texts.askDirectHow(other.name)),
      p(cls := "muted", texts.directPrivacy),
      div(
        cls := "row",
        button(
          cls := "main", tpe := "button", texts.ask,
          disabled <-- isOnline.map(!_),
          onClick --> { _ => tell(Input.GoDirect(other.id)); close() },
        ),
        button(tpe := "button", texts.cancel, onClick --> (_ => close())),
      ),
    )

  /** What the user can do about direct messages with this Snallian. */
  def snallButton(other: Snallian): Signal[HtmlElement] =
    state.map(_.direct(other.id)).distinct.map:
      case Direct.WaitsForOther => span(cls := "muted", texts.waitsForAnswer)
      case direct =>
        button(
          cls := "direct", tpe := "button", texts.snallDirect,
          aria.label := texts.snallDirectWith(other.name),
          onClick --> (_ => if direct == Direct.NotAsked then candidate.set(Some(other)) else tell(Input.GoDirect(other.id))),
        )

  /** A question from someone else, one at a time. It does not stop the user from doing something else first. */
  val question: Signal[Option[HtmlElement]] =
    state.map(s => s.directToMe.headOption.flatMap(s.snallian)).distinct.map(_.map: other =>
      sectionTag(
        cls := "question",
        role := "status",
        p(texts.asksDirect(other.name, other.userId.value)),
        p(cls := "muted", texts.answerDirectHow(other.name)),
        div(
          cls := "row",
          answerButton(other, isYes = true).amend(cls := "main"),
          answerButton(other, isYes = false),
        ),
      )
    )

  private def answerButton(other: Snallian, isYes: Boolean): HtmlElement = button(
    tpe := "button", if isYes then texts.yes else texts.noThanks,
    disabled <-- isOnline.map(!_),
    onClick --> (_ => tell(Input.AnswerDirect(other.id, isYes))),
  )
