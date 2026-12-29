package snallo.web

import snallo.*
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}

/** The path of the leaf that is shown, and a box where the user can choose another or create one. */
class Places(state: Signal[ClientState], texts: Texts, tell: Input => Unit):
  private val isShown = Var(false)
  private def close(): Unit = isShown.set(false)

  private val current = state.map(s => s.leaf.map(_.path).orElse(s.place)).distinct

  def openButton: HtmlElement = button(
    cls := "place", tpe := "button",
    title := texts.choosePlace,
    // The branch is cut off if there is not room for all of it.
    span(cls := "branch", child.text <-- current.map(_.fold("")(path => if path.branch.names.isEmpty then "/" else s"${path.branch.text}/"))),
    span(cls := "name", child.text <-- current.map(_.fold("")(_.name))),
    span(cls := "arrow", aria.hidden := true, "▾"),
    child.maybe <-- state.map(_.hasUnreadElsewhere).distinct.map(Option.when(_)(
      span(cls := "dot", role := "img", aria.label := texts.unreadElsewhere, title := texts.unreadElsewhere)
    )),
    onClick --> (_ => isShown.set(true)),
  )

  val dialog: Signal[Option[HtmlElement]] = isShown.signal.distinct.map(Option.when(_)(newDialog))

  private def newDialog: HtmlElement =
    val groups = state.map: s =>
      val home = s.self.map(me => Tree.home(me.userId))
      val (own, others) = s.leaves.sortBy(l => (!Tree.isMe(l.path), l.path.text)).partition(l => home.exists(l.path.isIn))
      val (forEveryone, invited) = others.partition(_.isForEveryone)
      Seq(texts.yours -> own, texts.invitedTo -> invited, texts.forEveryone -> forEveryone)
        .map((title, leaves) => title -> leaves.map(l => (l.id, l.path))).filter(_._2.nonEmpty)
    .distinct
    Dialog(Val(texts.choosePlace), () => close(),
      h2(texts.choosePlace),
      div(
        cls := "places",
        children <-- groups.combineWith(current).map: (groups, current) =>
          groups.map((title, leaves) => sectionTag(h3(title), leaves.map((id, path) => choice(id, path, current.contains(path))))),
      ),
      createForm,
      button(tpe := "button", texts.close, onClick --> (_ => close())),
    )

  private def choice(leaf: LeafId, path: Path, isCurrent: Boolean): HtmlElement = button(
    tpe := "button",
    cls("current") := isCurrent,
    aria.current := (if isCurrent then "page" else "false"),
    span(cls := "path", span(cls := "branch", s"${path.branch.text}/"), span(cls := "name", path.name)),
    child.maybe <-- state.map(_.nbrOfUnread(leaf)).distinct.map(n => Option.when(n > 0)(
      span(cls := "unread", title := texts.unread(n), span(cls := "dot", aria.hidden := true), if n > 99 then "99+" else n.toString)
    )),
    onClick --> { _ => tell(Input.GoTo(Some(path))); close() },
  )

  private def createForm: HtmlElement =
    val typed = Var("")
    val name = typed.signal.map(Path.nameFrom(_, space = "_"))
    val home = state.map(_.self.fold("")(me => s"${Tree.home(me.userId).text}/")).distinct
    form(
      cls := "create",
      h3(texts.newChannel),
      input(
        placeholder := texts.nameOfChannel,
        aria.label := texts.nameOfChannel,
        autoComplete := "off",
        maxLength := Path.MaxNameLength,
        controlled(value <-- typed, onInput.mapToValue --> typed),
      ),
      p(cls := "muted", child.text <-- home.combineWith(name).map((home, name) => if name.isEmpty then texts.newChannelHow else home + name)),
      button(
        tpe := "submit", texts.create,
        disabled <-- name.combineWith(state.map(_.isOnline).distinct).map((name, isOnline) => name.isEmpty || !isOnline),
      ),
      onSubmit.preventDefault.compose(_.withCurrentValueOf(name)) --> { (_, name) =>
        tell(Input.CreateChannel(name))
        close()
      },
    )
