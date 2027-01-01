package snallo.web

import snallo.*
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom

/** What Snallians can do with a snall that they have written. */
class SnallMenu(leaf: LeafId, state: Signal[ClientState], texts: Texts, tell: Input => Unit):
  import SnallMenu.Shown

  private val isOffline = state.map(!_.isOnline).distinct
  private val shown = Var(Option.empty[Shown])
  private def close(): Unit = shown.set(None)

  val dialog: Signal[Option[HtmlElement]] = shown.signal.map(_.map:
    case Shown.Choices(nr, text)  => choices(nr, text)
    case Shown.Editing(nr, text)  => editing(nr, text)
    case Shown.Deleting(nr, text) => deleting(nr, text)
  )

  def openButton(nr: EntryNr, text: String): HtmlElement = button(
    cls := "more", tpe := "button", "⋮",
    aria.label := texts.changeSnall,
    title := texts.changeSnall,
    onClick --> (_ => shown.set(Some(Shown.Choices(nr, text)))),
  )

  private def choices(nr: EntryNr, text: String): HtmlElement =
    val preview = quote(text)
    // If the web browser does not let the page copy, the text is selected, so that the user can do it.
    def select(): Unit = dom.window.getSelection().selectAllChildren(preview.ref)
    Dialog(Val(texts.changeSnall), () => close(),
      preview,
      div(
        cls := "choices",
        button(cls := "edit", tpe := "button", texts.edit, disabled <-- isOffline, onClick --> (_ => shown.set(Some(Shown.Editing(nr, text))))),
        button(cls := "delete", tpe := "button", texts.delete, disabled <-- isOffline, onClick --> (_ => shown.set(Some(Shown.Deleting(nr, text))))),
        InviteLink.copyButton(text, texts.copy, texts, onFail = () => select()),
        button(tpe := "button", texts.close, onClick --> (_ => close())),
      ),
    )

  private def editing(nr: EntryNr, before: String): HtmlElement =
    val draft = Var(before)
    val nbrOfTooMany = draft.signal.map(_.trim.length - Protocol.MaxTextLength)
    val cannotSave = draft.signal.combineWith(nbrOfTooMany, isOffline).map((text, tooMany, offline) => text.isBlank || tooMany > 0 || offline).distinct
    Dialog(Val(texts.edit), () => close(),
      form(
        cls := "edit-snall",
        textArea(
          rows := 5,
          aria.label := texts.edit,
          dir := "auto",
          controlled(value <-- draft, onInput.mapToValue --> draft),
          onKeyDown.filter(ChannelView.isSendKey).preventDefault.compose(_.sample(cannotSave)) --> (cannot => if !cannot then save(nr, before, draft.now())),
          // After the box, which otherwise takes the focus.
          onMountCallback(context => dom.window.requestAnimationFrame(_ => context.thisNode.ref.focus())),
        ),
        child.maybe <-- nbrOfTooMany.map(n => Option.when(n > 0)(n)).distinct.map(_.map(n => p(cls := "problem", role := "status", texts.tooLong(n)))),
        div(
          cls := "row",
          button(cls := "main", tpe := "submit", texts.save, disabled <-- cannotSave),
          button(tpe := "button", texts.cancel, onClick --> (_ => close())),
        ),
        onSubmit.preventDefault --> (_ => save(nr, before, draft.now())),
      ),
    )

  private def save(nr: EntryNr, before: String, text: String): Unit =
    if text.trim != before then tell(Input.Edit(leaf, nr, text.trim))
    close()

  private def deleting(nr: EntryNr, text: String): HtmlElement =
    Dialog(Val(texts.deleteSnall), () => close(),
      h2(texts.deleteSnall),
      quote(text),
      p(cls := "muted", child.text <-- state.map(_.purgeAfterDays).distinct.map(texts.deleteSnallHow)),
      div(
        cls := "row",
        button(
          cls := "main", tpe := "button", texts.delete, disabled <-- isOffline,
          onClick --> { _ => tell(Input.Delete(leaf, nr)); close() },
        ),
        button(tpe := "button", texts.cancel, onClick --> (_ => close())),
      ),
    )

  private def quote(text: String): HtmlElement = div(cls := "quote", dir := "auto", text)

object SnallMenu:
  /** The text is what the snall said when the menu was opened. */
  private enum Shown:
    case Choices(nr: EntryNr, text: String)
    case Editing(nr: EntryNr, text: String)
    case Deleting(nr: EntryNr, text: String)
