package snallo.web

import snallo.*
import snallo.client.{Access, ClientState, Input, Invitation, Notice}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom
import scala.scalajs.js

/** The whole page in one language. It shows the state, and tells the client what the member does. */
class View(state: Signal[ClientState], language: Language, tell: Input => Unit):
  private val texts = language.texts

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
        texts.welcome,
        p(texts.joinHow),
        button(
          cls := "main", tpe := "button", texts.join,
          disabled <-- isPressed,
          onClick --> { _ => isPressed.set(true); tell(Input.Join) },
        ),
        p(cls := "muted", texts.joinWhere),
        p(cls := "muted", texts.earlyVersion),
      )
    case Access.NoInvitation  => front(texts.needInvitation, p(texts.needInvitationHow))
    case Access.CannotSaveKey => front(texts.cannotSave, p(texts.cannotSaveHow), reloadButton)
    case Access.Refused(reason) =>
      val (title, how) = texts.refused(reason)
      front(title, p(how), reloadButton)
    case Access.Joining(_) => front(texts.joining, status)
    case _                 => front(texts.starting, status)

  private def front(title: String, content: Modifier[HtmlElement]*): HtmlElement =
    mainTag(cls := "front", Settings.openButton(texts), img(src := "/icon.svg", alt := ""), h1(title), content)

  private def reloadButton = button(tpe := "button", texts.tryAgain, onClick --> (_ => dom.window.location.reload()))

  private def status = span(
    cls := "status",
    role := "status",
    child.text <-- state.map(_.link).map(texts.status).distinct,
  )

  private def chatPage(channel: Channel): HtmlElement =
    val isShowingMembers = Var(false) // only matters on narrow screens, where there is not room for both
    div(
      cls := "app",
      headerTag(
        cls := "top",
        div(cls := "title", h1(channel.name), status),
        button(
          cls := "show-members", tpe := "button",
          child.text <-- isShowingMembers.signal.map(if _ then texts.backToChat else texts.members),
          onClick --> (_ => isShowingMembers.update(!_)),
        ),
        Settings.openButton(texts),
      ),
      mainTag(
        cls := "middle",
        cls("with-members") <-- isShowingMembers,
        membersPanel,
        ChannelView(channel.id, state, language, tell).element,
      ),
    )

  private def membersPanel: HtmlElement =
    val canInvite = state.map(s => s.isOnline && !s.isInviting).distinct
    val shown = state.map(s => (s.members.sortBy(_.name.toLowerCase), s.me, s.isAdmin)).distinct
    val name = Var("")
    asideTag(
      cls := "members",
      h2(texts.members),
      ul(
        children <-- shown.map: (members, me, isAdmin) =>
          members.map: member =>
            val isMe = me.contains(member.id)
            li(
              span(if isMe then s"${member.name} (${texts.you})" else member.name),
              Option.when(isMe || isAdmin)(button(
                tpe := "button", texts.addDevice,
                aria.label := s"${texts.addDevice}: ${member.name}",
                disabled <-- canInvite.map(!_),
                onClick --> (_ => tell(Input.InviteDevice(member.id))),
              )),
            )
      ),
      child.maybe <-- shown.map(_._3).distinct.map(Option.when(_)(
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
            tell(Input.Invite(name.now().trim))
            name.set("")
          },
        )
      )),
      p(cls := "muted", texts.earlyVersion),
    )

  private def showNotice(notice: Notice): HtmlElement =
    val text = texts.notice(notice)
    Dialog(Val(text), () => tell(Input.CloseNotice),
      p(text),
      button(cls := "main", tpe := "button", texts.close, onClick --> (_ => tell(Input.CloseNotice))),
    )

  private def showInvitation(invitation: Invitation): HtmlElement =
    val link = s"${dom.window.location.origin}/#invite=${invitation.code.value}"
    val isCopied = Var(false)
    val navigator = dom.window.navigator.asInstanceOf[js.Dynamic]
    val linkBox = input(readOnly := true, value := link, aria.label := texts.linkFor(invitation.name), onFocus --> (_.target.asInstanceOf[dom.HTMLInputElement].select()))
    Dialog(Val(texts.linkFor(invitation.name)), () => tell(Input.CloseInvitation),
      h2(texts.linkFor(invitation.name)),
      p(texts.linkHow(invitation.name)),
      linkBox,
      div(
        cls := "row",
        button(
          cls := "main", tpe := "button",
          child.text <-- isCopied.signal.map(if _ then texts.copied else texts.copy),
          onClick --> { _ =>
            import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
            navigator.clipboard.writeText(link).asInstanceOf[js.Promise[Unit]].toFuture.foreach(_ => isCopied.set(true))
          },
        ),
        Option.when(!js.isUndefined(navigator.share))(
          button(tpe := "button", texts.share, onClick --> { _ =>
            // The promise fails if the member changes their mind, which is fine.
            navigator.share(js.Dynamic.literal(url = link)).applyDynamic("catch")((_: js.Any) => ())
          })
        ),
        button(tpe := "button", texts.close, onClick --> (_ => tell(Input.CloseInvitation))),
      ),
    )
