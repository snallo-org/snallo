package snallo.web

import snallo.*
import snallo.client.{Access, ClientState, Input, Invitation, Notice}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom
import scala.scalajs.js

/** The whole page. It shows the state, and tells the client what the member does. */
class View(state: Signal[ClientState], tell: Input => Unit):

  val element: HtmlElement =
    val access = state.map(_.access).distinct
    // What has been shown once stays while the connection is lost, so that the member can go on reading and writing.
    val channel = state.map(s => s.access match
      case _: Access.Joined => s.channels.headOption // there is only one in alpha
      case _                => None
    ).distinct
    div(
      height := "100%",
      child <-- access.combineWith(channel).map:
        case (_, Some(channel)) => chatPage(channel)
        case (access, None)     => frontPage(access),
      child.maybe <-- state.map(_.notice).distinct.map(_.map(showNotice)),
      child.maybe <-- state.map(_.invitation).distinct.map(_.map(showInvitation)),
    )

  private def frontPage(access: Access): HtmlElement = access match
    case Access.Invited(_) =>
      val isPressed = Var(false)
      front(
        Texts.Welcome,
        p(Texts.JoinHow),
        button(
          cls := "main", tpe := "button", Texts.Join,
          disabled <-- isPressed,
          onClick --> { _ => isPressed.set(true); tell(Input.Join) },
        ),
        p(cls := "muted", Texts.JoinWhere),
        p(cls := "muted", Texts.EarlyVersion),
      )
    case Access.NoInvitation  => front(Texts.NeedInvitation, p(Texts.NeedInvitationHow))
    case Access.CannotSaveKey => front(Texts.CannotSave, p(Texts.CannotSaveHow), reloadButton)
    case Access.Refused(reason) =>
      val (title, how) = Texts.refused(reason)
      front(title, p(how), reloadButton)
    case Access.Joining(_) => front(Texts.Joining, status)
    case _                 => front(Texts.Starting, status)

  private def front(title: String, content: Modifier[HtmlElement]*): HtmlElement =
    mainTag(cls := "front", img(src := "/icon.svg", alt := ""), h1(title), content)

  private def reloadButton = button(tpe := "button", Texts.TryAgain, onClick --> (_ => dom.window.location.reload()))

  private def status = span(
    cls := "status",
    role := "status",
    child.text <-- state.map(_.link).map(Texts.status).distinct,
  )

  private def chatPage(channel: Channel): HtmlElement =
    val isShowingMembers = Var(false) // only matters on narrow screens, where there is not room for both
    div(
      cls := "app",
      headerTag(
        cls := "top",
        h1(channel.name),
        status,
        button(
          cls := "show-members", tpe := "button",
          child.text <-- isShowingMembers.signal.map(if _ then Texts.BackToChat else Texts.Members),
          onClick --> (_ => isShowingMembers.update(!_)),
        ),
      ),
      mainTag(
        cls := "middle",
        cls("with-members") <-- isShowingMembers,
        membersPanel,
        ChannelView(channel.id, state, tell).element,
      ),
    )

  private def membersPanel: HtmlElement =
    val canInvite = state.map(s => s.isOnline && !s.isInviting).distinct
    val shown = state.map(s => (s.members.sortBy(_.name.toLowerCase), s.me, s.isAdmin)).distinct
    val name = Var("")
    asideTag(
      cls := "members",
      h2(Texts.Members),
      ul(
        children <-- shown.map: (members, me, isAdmin) =>
          members.map: member =>
            val isMe = me.contains(member.id)
            li(
              span(if isMe then s"${member.name} (${Texts.You})" else member.name),
              Option.when(isMe || isAdmin)(button(
                tpe := "button", Texts.AddDevice,
                aria.label := s"${Texts.AddDevice}: ${member.name}",
                disabled <-- canInvite.map(!_),
                onClick --> (_ => tell(Input.InviteDevice(member.id))),
              )),
            )
      ),
      child.maybe <-- shown.map(_._3).distinct.map(Option.when(_)(
        form(
          h2(Texts.InviteSomeone),
          input(
            placeholder := Texts.NameOfNew,
            aria.label := Texts.NameOfNew,
            autoComplete := "off",
            maxLength := Protocol.MaxNameLength,
            controlled(value <-- name, onInput.mapToValue --> name),
          ),
          button(
            tpe := "submit", Texts.CreateLink,
            disabled <-- name.signal.combineWith(canInvite).map((n, can) => !can || !Validate.isNameOk(n.trim)),
          ),
          onSubmit.preventDefault --> { _ =>
            tell(Input.Invite(name.now().trim))
            name.set("")
          },
        )
      )),
      p(cls := "muted", Texts.EarlyVersion),
    )

  private def dialogBox(title: String, close: Input, content: Modifier[HtmlElement]*): HtmlElement =
    div(
      cls := "notice",
      div(
        cls := "box",
        role := "dialog",
        htmlAttr("aria-modal", com.raquo.laminar.codecs.StringAsIsCodec) := "true",
        aria.label := title,
        tabIndex := -1,
        content,
        onMountCallback(_.thisNode.ref.focus()),
      ),
      onKeyDown.filter(_.key == "Escape") --> (_ => tell(close)),
    )

  private def showNotice(notice: Notice): HtmlElement =
    val text = Texts.notice(notice)
    dialogBox(text, Input.CloseNotice,
      p(text),
      button(cls := "main", tpe := "button", Texts.Close, onClick --> (_ => tell(Input.CloseNotice))),
    )

  private def showInvitation(invitation: Invitation): HtmlElement =
    val link = s"${dom.window.location.origin}/#invite=${invitation.code.value}"
    val isCopied = Var(false)
    val navigator = dom.window.navigator.asInstanceOf[js.Dynamic]
    val linkBox = input(readOnly := true, value := link, aria.label := Texts.linkFor(invitation.name), onFocus --> (_.target.asInstanceOf[dom.HTMLInputElement].select()))
    dialogBox(Texts.linkFor(invitation.name), Input.CloseInvitation,
      h2(Texts.linkFor(invitation.name)),
      p(Texts.linkHow(invitation.name)),
      linkBox,
      div(
        cls := "row",
        button(
          cls := "main", tpe := "button",
          child.text <-- isCopied.signal.map(if _ then Texts.Copied else Texts.Copy),
          onClick --> { _ =>
            import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
            navigator.clipboard.writeText(link).asInstanceOf[js.Promise[Unit]].toFuture.foreach(_ => isCopied.set(true))
          },
        ),
        Option.when(!js.isUndefined(navigator.share))(
          button(tpe := "button", Texts.Share, onClick --> { _ =>
            // The promise fails if the member changes their mind, which is fine.
            navigator.share(js.Dynamic.literal(url = link)).applyDynamic("catch")((_: js.Any) => ())
          })
        ),
        button(tpe := "button", Texts.Close, onClick --> (_ => tell(Input.CloseInvitation))),
      ),
    )
