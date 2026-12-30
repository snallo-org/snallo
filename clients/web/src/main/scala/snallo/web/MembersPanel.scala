package snallo.web

import snallo.*
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}
import scala.scalajs.js

/** Who can see the leaf that is shown, and who the user is. */
class MembersPanel(state: Signal[ClientState], language: Language, direct: DirectMessages, tell: Input => Unit):
  private val texts = language.texts
  private val leaf = state.map(_.leaf).distinct
  private val canInvite = state.map(_.canAskForInvitation).distinct

  val element: HtmlElement = asideTag(
    cls := "members",
    child.maybe <-- leaf.map(_.map(_.audience)).distinct.map(_.map(whoCanSee)),
    child.maybe <-- state.map(s => s.leaf.filter(l => s.me.exists(l.canInvite)).map(_.id)).distinct.map(_.map(leaf => div(cls := "invite", inviteForm(leaf), groupSection(leaf)))),
    child.maybe <-- state.map(s => s.leaf.filter(s.canRename).map(l => (l.id, l.path))).distinct.map(_.map(renameForm)),
    child.maybe <-- state.map(s => s.leaf.filter(_.isDirect).map(l => (l.id, s.me.exists(l.closedBy.contains)))).distinct.map(_.map(closeDirect)),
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
        leaf.members.flatMap(s.snallian).sortBy(_.name.toLowerCase)
          .map(m => (m, s.me.contains(m.id), leaf.owner.contains(m.id), !s.me.contains(m.id) && !leaf.isDirect))
    .distinct
    ul(children <-- shown.map(_.map: (member, isMe, isOwner, canGoDirect) =>
      val remarks = Seq(Option.when(isMe)(texts.you), Option.when(isOwner)(texts.owner)).flatten
      li(
        div(
          span(member.name + (if remarks.isEmpty then "" else remarks.mkString(" (", ", ", ")"))),
          span(cls := "muted", member.userId.value),
        ),
        Option.when(canGoDirect)(child <-- direct.snallButton(member)),
      )
    ))

  private def you(self: Snallian): HtmlElement = sectionTag(
    cls := "you",
    h2(texts.youAre),
    div(span(self.name), span(cls := "muted", self.userId.value)),
    child.maybe <-- state.map(_.ownClients).distinct.map(_.filter(_.nbrOfClients > 1).map: own =>
      p(cls := "muted nbr-of-clients", texts.ownClients(own.nbrOfClients, date(own.latest)))),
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

  /** One link that many can use. */
  private def groupSection(leaf: LeafId): HtmlElement =
    val open = state.map(_.groupInvites.get(leaf)).distinct
    sectionTag(
      cls := "group",
      h2(texts.inviteGroup),
      child <-- open.map(_.isDefined).distinct.map: isOpen =>
        if !isOpen then groupForm(leaf)
        else div(
          p(child.text <-- open.map(_.fold("")(g => texts.groupStatus(g.nbrOfJoined, g.maxNbrOfPeople, date(g.until))))),
          button(cls := "show-link", tpe := "button", texts.showLink, onClick --> (_ => tell(Input.ShowGroupInvite(leaf)))),
          button(
            cls := "close-link", tpe := "button", texts.closeLink,
            disabled <-- state.map(!_.isOnline).distinct,
            onClick --> (_ => tell(Input.CloseGroupInvite(leaf))),
          ),
        ),
    )

  private def groupForm(leaf: LeafId): HtmlElement =
    val typed = Var("40")
    val chosen = typed.signal.map(_.toIntOption.filter(n => n >= 1 && n <= Protocol.MaxNbrInGroup))
    form(
      label(
        span(texts.atMost),
        input(tpe := "number", minAttr := "1", maxAttr := Protocol.MaxNbrInGroup.toString, controlled(value <-- typed, onInput.mapToValue --> typed)),
      ),
      button(tpe := "submit", texts.createGroupLink, disabled <-- chosen.combineWith(canInvite).map((n, can) => n.isEmpty || !can)),
      onSubmit.preventDefault.compose(_.withCurrentValueOf(chosen)) --> ((_, n) => n.foreach(n => tell(Input.InviteGroup(leaf, n)))),
    )

  private def renameForm(leaf: LeafId, path: Path): HtmlElement =
    val typed = Var(path.name)
    val name = typed.signal.map(Path.nameFrom(_, space = "_"))
    form(
      cls := "rename",
      h2(texts.rename),
      input(
        aria.label := texts.nameOfChannel,
        autoComplete := "off",
        autoCapitalize := "none",
        spellCheck := false,
        maxLength := Path.MaxNameLength,
        controlled(value <-- typed, onInput.mapToValue --> typed),
      ),
      p(cls := "muted", child.text <-- name.map(n => if n.isEmpty || n == path.name then texts.renameHow else (path.branch / n).text)),
      button(
        tpe := "submit", texts.doRename,
        disabled <-- name.combineWith(state.map(_.isOnline).distinct).map((n, isOnline) => n.isEmpty || n == path.name || !isOnline),
      ),
      onSubmit.preventDefault.compose(_.withCurrentValueOf(name)) --> ((_, n) => tell(Input.Rename(leaf, n))),
    )

  private def closeDirect(leaf: LeafId, isClosedByMe: Boolean): HtmlElement = sectionTag(
    cls := "close-direct",
    h2(if isClosedByMe then texts.youHaveClosed else texts.closeDirect),
    p(cls := "muted", if isClosedByMe then texts.openDirectHow else texts.closeDirectHow),
    button(
      tpe := "button", if isClosedByMe then texts.openAgain else texts.close,
      disabled <-- state.map(!_.isOnline).distinct,
      onClick --> (_ => tell(if isClosedByMe then Input.OpenDirect(leaf) else Input.CloseDirect(leaf))),
    ),
  )

  private def date(at: Millis): String =
    new js.Date(at.value.toDouble).asInstanceOf[js.Dynamic]
      .toLocaleDateString(language.code, js.Dynamic.literal(day = "numeric", month = "long")).asInstanceOf[String]
