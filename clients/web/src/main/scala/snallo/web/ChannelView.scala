package snallo.web

import snallo.*
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom
import scala.scalajs.js

/** The snalls of a channel, and the box to write in. */
class ChannelView(leaf: LeafId, audience: Audience, state: Signal[ClientState], language: Language, tell: Input => Unit):
  private val texts = language.texts
  private val shownRows = state.map(Row.all(_, leaf, language)).distinct
  private val history = state.map(_.history(leaf)).distinct
  private val menu = SnallMenu(leaf, state, texts, tell)
  private val draft = Var(BrowserStore.loadDraft(leaf))
  private val nbrOfTooMany = draft.signal.map(_.trim.length - Protocol.MaxTextLength)

  /** True as long as the user has not scrolled up. New snalls are then scrolled into view. */
  private val isAtBottom = Var(true)
  private val lastSeen = Var(0L)
  private val hasNewer = history.combineWith(isAtBottom.signal, lastSeen.signal).map: (h, atBottom, seen) =>
    !atBottom && h.nbrAfter(EntryNr(seen)) > 0

  /** Those who have closed the channel, which then nobody can write in. */
  private val closedBy = state.map: s =>
    s.leaves.find(_.id == leaf).toVector.flatMap(_.closedBy).map(id => if s.me.contains(id) then None else Some(s.snallian(id).fold(texts.unknown)(_.name)))
  .distinct

  private var firstNr = Option.empty[EntryNr]
  private var lastNr = Option.empty[EntryNr]
  private var hasMoreAbove = false
  /** The content has changed, and `adjust` will soon scroll. Until then it is not the user who has scrolled. */
  private var isChanging = false
  /** From the top of what is visible to the end. It is kept when earlier snalls are added above. */
  private var distanceToEnd = 0.0

  private val log = div(
    cls := "log",
    role := "log",
    tabIndex := 0,
    child.maybe <-- history.map(_.hasEarlier).distinct.map(Option.when(_)(
      button(cls := "earlier", tpe := "button", texts.earlier, onClick --> (_ => tell(Input.ReadEarlier(leaf))))
    )),
    child.maybe <-- state.map(s => s.isOnline && s.histories.contains(leaf) && !s.history(leaf).hasEarlier && Row.all(s, leaf, language).isEmpty).distinct
      .map(Option.when(_)(p(cls := "empty muted", texts.noSnalls(audience)))),
    children <-- shownRows.split(_.key)((_, first, row) => showRow(first, row)),
    onScroll --> (_ => if !isChanging then scrolled()),
  )

  val element: HtmlElement = sectionTag(
    cls := "chat",
    Option.when(audience == Audience.OnlyMe)(p(cls := "purpose muted", texts.onlyForMe)),
    log,
    child.maybe <-- menu.dialog,
    child.maybe <-- closedBy.map(by => Option.when(by.nonEmpty)(
      p(cls := "closed", role := "status", texts.closed(byMe = by.contains(None), byOther = by.flatten.headOption))
    )),
    form(
      cls := "write",
      display <-- closedBy.map(by => if by.isEmpty then "" else "none"),
      child.maybe <-- hasNewer.distinct.map(Option.when(_)(
        button(cls := "newer main", tpe := "button", texts.newSnalls, onClick --> (_ => scrollToBottom()))
      )),
      child.maybe <-- nbrOfTooMany.map(n => Option.when(n > 0)(n)).distinct.map(_.map: n =>
        div(cls := "too-long", role := "status", texts.tooLong(n))),
      writeBox,
      button(
        cls := "main",
        tpe := "submit",
        texts.send,
        disabled <-- draft.signal.combineWith(nbrOfTooMany).map((text, tooMany) => text.isBlank || tooMany > 0),
        // Otherwise the keyboard of a phone goes away for each snall.
        onMouseDown.preventDefault --> (_ => ()),
      ),
      onSubmit.preventDefault --> (_ => send()),
    ),
    windowEvents(_ => eventProp[dom.Event]("focus")) --> (_ => tellSeen()),
    onMountCallback: context =>
      import context.owner
      history.foreach: h =>
        if firstNr.isDefined && h.firstNr != firstNr then hasMoreAbove = true
        firstNr = h.firstNr
        lastNr = h.lastNr
      shownRows.foreach: _ =>
        isChanging = true
        dom.window.requestAnimationFrame(_ => adjust())
      draft.signal.foreach(BrowserStore.saveDraft(leaf, _))
      // The keyboard of a phone, or a longer draft, makes the log lower.
      dom.ResizeObserver((_, _) => adjust()).observe(log.ref),
  )

  /** Scrolls after something has been added, so that the user can go on reading. */
  private def adjust(): Unit =
    isChanging = false
    if isAtBottom.now() then scrollToBottom()
    else if hasMoreAbove then log.ref.scrollTop = log.ref.scrollHeight - distanceToEnd
    hasMoreAbove = false

  private def scrollToBottom(): Unit =
    log.ref.scrollTop = log.ref.scrollHeight
    scrolled()

  private def scrolled(): Unit =
    distanceToEnd = log.ref.scrollHeight - log.ref.scrollTop
    val isAtEnd = distanceToEnd - log.ref.clientHeight < 40
    isAtBottom.set(isAtEnd)
    if isAtEnd then
      lastNr.foreach(nr => lastSeen.set(nr.value))
      tellSeen()

  /** What comes while the user is doing something in another window, or looks at the list of members on a phone, is still unread. */
  private def tellSeen(): Unit =
    val isShown = dom.document.hasFocus() && log.ref.clientHeight > 0
    if isShown && isAtBottom.now() then lastNr.foreach(nr => tell(Input.Seen(leaf, nr)))

  private def writeBox = textArea(
    rows := 1,
    placeholder := texts.writeSnall(audience),
    aria.label := texts.writeSnall(audience),
    dir := "auto",
    controlled(value <-- draft, onInput.mapToValue --> draft),
    // Enter sends, except on a touch screen, where it is a new line and the button sends.
    onKeyDown.filter(ChannelView.isSendKey).preventDefault --> (_ => send()),
    inContext: box =>
      draft.signal --> { _ =>
        // Measuring makes the box low for a moment, which can move the log.
        val wasAtBottom = isAtBottom.now()
        box.ref.style.height = "auto"
        box.ref.style.height = s"${box.ref.scrollHeight + 2}px"
        if wasAtBottom then log.ref.scrollTop = log.ref.scrollHeight
      },
  )

  private def send(): Unit =
    val text = draft.now().trim
    if text.nonEmpty && text.length <= Protocol.MaxTextLength then
      draft.set("")
      isAtBottom.set(true)
      tell(Input.Write(leaf, SendId(newId()), text))

  private def newId(): String = js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]

  private def showRow(first: Row, row: Signal[Row]): HtmlElement = first match
    case Row.Day(date) => div(cls := "day", date)

    case written: Row.Written =>
      // A name can become known later, and an earlier snall can turn out to be from the same Snallian.
      val current = row.map { case w: Row.Written => w; case _ => written }
      div(
        cls := "snall",
        cls("own") := written.isOwn,
        cls("first") <-- current.map(_.isFirst),
        child.maybe <-- current.map(w => Option.when(w.isFirst && !w.isOwn)(div(cls := "by", w.by))),
        cls("deleted") <-- current.map(_.text.isEmpty),
        div(cls := "text", child.text <-- current.map(_.text.getOrElse(texts.deletedSnall)).distinct),
        div(cls := "time", child.text <-- current.map(w => if w.isEdited then s"${w.time} · ${texts.edited}" else w.time).distinct),
        Option.when(written.isOwn)(
          child.maybe <-- current.map(_.text).distinct.map(_.map(text => menu.openButton(written.nr, text)))
        ),
      )

    case note: Row.Note =>
      // A name can become known later.
      div(cls := "day note", child.text <-- row.map { case n: Row.Note => n.text; case _ => note.text }.distinct)

    case Row.Waiting(outgoing, _) =>
      val text = outgoing.content.textIfAny.getOrElse("")
      val isRefused = row.map { case Row.Waiting(o, _) => o.problem.isDefined; case _ => false }.distinct
      val isOnline = row.map { case Row.Waiting(_, online) => online; case _ => false }.distinct
      div(
        cls := "snall own waiting",
        cls("refused") <-- isRefused,
        div(cls := "text", text),
        div(cls := "time", child.text <-- isRefused.combineWith(isOnline).map: (refused, online) =>
          if refused then texts.notSent else if online then texts.sending else texts.waitsForConnection),
        child.maybe <-- isRefused.map(Option.when(_)(
          button(tpe := "button", texts.remove, onClick --> (_ => tell(Input.Discard(outgoing.sendId))))
        )),
      )

object ChannelView:
  /** Enter, except on a touch screen, where it is a new line. */
  def isSendKey(e: dom.KeyboardEvent): Boolean = e.key == "Enter" && !e.shiftKey && !e.isComposing && !isTouchScreen

  private def isTouchScreen: Boolean = dom.window.matchMedia("(pointer: coarse)").matches
