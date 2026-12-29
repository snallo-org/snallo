package snallo.web

import snallo.*
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}

/** Who can see the leaf that is shown, and who the user is. */
class MembersPanel(state: Signal[ClientState], texts: Texts, tell: Input => Unit):
  private val leaf = state.map(_.leaf).distinct
  private val canInvite = state.map(s => s.isOnline && !s.isInviting).distinct

  val element: HtmlElement = asideTag(
    cls := "members",
    child.maybe <-- leaf.map(_.map(_.audience)).distinct.map(_.map(whoCanSee)),
    child.maybe <-- state.map(s => s.leaf.filter(l => s.me.exists(l.canInvite)).map(_.id)).distinct.map(_.map(inviteForm)),
    child.maybe <-- state.map(_.self).distinct.map(_.map(you)),
    p(cls := "muted", texts.earlyVersion),
  )

  private def whoCanSee(audience: Audience): HtmlElement = sectionTag(
    h2(texts.members),
    audience match
      case Audience.Members => list
      case _                => p(texts.whoCanSee(audience)),
  )

  private def list: HtmlElement =
    val shown = state.map: s =>
      s.leaf.toVector.flatMap: leaf =>
        leaf.members.flatMap(s.snallian).sortBy(_.name.toLowerCase).map(m => (m, s.me.contains(m.id), leaf.owner.contains(m.id)))
    .distinct
    ul(children <-- shown.map(_.map: (member, isMe, isOwner) =>
      val remarks = Seq(Option.when(isMe)(texts.you), Option.when(isOwner)(texts.owner)).flatten
      li(
        span(member.name + (if remarks.isEmpty then "" else remarks.mkString(" (", ", ", ")"))),
        span(cls := "muted", member.userId.value),
      )
    ))

  private def you(self: Snallian): HtmlElement = sectionTag(
    cls := "you",
    h2(texts.youAre),
    div(span(self.name), span(cls := "muted", self.userId.value)),
    button(
      tpe := "button", texts.addClient,
      disabled <-- canInvite.map(!_),
      onClick --> (_ => tell(Input.InviteClient(self.id))),
    ),
  )

  private def inviteForm(leaf: LeafId): HtmlElement =
    val name = Var("")
    form(
      h2(texts.inviteSomeone),
      input(
        placeholder := texts.nameOfNew,
        aria.label := texts.nameOfNew,
        autoComplete := "off",
        maxLength := Protocol.MaxNameLength,
        controlled(value <-- name, onInput.mapToValue --> name),
      ),
      button(
        tpe := "submit", texts.createLink,
        disabled <-- name.signal.combineWith(canInvite).map((n, can) => !can || !Validate.isNameOk(n.trim)),
      ),
      onSubmit.preventDefault --> { _ =>
        tell(Input.Invite(leaf, name.now().trim))
        name.set("")
      },
    )
