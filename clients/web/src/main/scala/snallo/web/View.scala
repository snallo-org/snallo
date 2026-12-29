package snallo.web

import snallo.*
import snallo.client.{Access, ClientState, Input, Invitation, Invitee, Notice, Offer}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom
import scala.scalajs.js

/** The whole page in one language. It shows the state, and tells the client what the user does. */
class View(state: Signal[ClientState], language: Language, tell: Input => Unit):
  private val texts = language.texts

  val element: HtmlElement =
    // None when the user is inside. That stays while the connection is lost, so that the user can go on reading and writing.
    val front = state.map(s => s.access match
      case _: Access.Joined if s.me.isDefined => None
      case access                             => Some(access)
    ).distinct
    div(
      height := "100%",
      child <-- front.map(_.fold(insidePage)(frontPage)),
      child.maybe <-- state.map(_.offer).distinct.map(_.map(showOffer)),
      child.maybe <-- state.map(_.notice).distinct.map(_.map(showNotice)),
      child.maybe <-- state.map(_.invitation).distinct.map(_.map(showInvitation)),
    )

  private def frontPage(access: Access): HtmlElement = access match
    case Access.Invited(_, None) => front(texts.opening, status)
    case Access.Invited(_, Some(InviteInfo.ForPerson(by, path))) =>
      front(
        texts.welcome,
        p(texts.invitedBy(by, path)),
        JoinForm(state, texts, tell).element,
        p(cls := "muted", texts.joinHow),
        p(cls := "muted", texts.joinWhere),
        p(cls := "muted", texts.earlyVersion),
      )
    case Access.Invited(_, Some(InviteInfo.ForClient(name))) =>
      val isPressed = Var(false)
      front(
        texts.welcomeBack(name),
        p(texts.newClientHow),
        button(
          cls := "main", tpe := "button", texts.useHere,
          disabled <-- isPressed,
          onClick --> { _ => isPressed.set(true); tell(Input.Join(None)) },
        ),
        p(cls := "muted", texts.joinWhere),
      )
    case Access.NoInvitation  => front(texts.needInvitation, p(texts.needInvitationHow), wayBack)
    case Access.CannotSaveKey => front(texts.cannotSave, p(texts.cannotSaveHow), reloadButton)
    case Access.Refused(reason) =>
      val (title, how) = texts.refused(reason)
      front(title, p(how), reloadButton, Option.when(reason != Reason.WrongVersion)(wayBack))
    case Access.Joining(_) => front(texts.joining, status)
    case _                 => front(texts.starting, status)

  private def wayBack = MailForms(state, language, tell).wayBack

  private def front(title: String, content: Modifier[HtmlElement]*): HtmlElement =
    mainTag(cls := "front", Settings.openButton(texts), img(src := "/icon.svg", alt := ""), h1(title), content)

  private def reloadButton = button(tpe := "button", texts.tryAgain, onClick --> (_ => dom.window.location.reload()))

  private def status = span(
    cls := "status",
    role := "status",
    child.text <-- state.map(_.link).map(texts.status).distinct,
  )

  private def insidePage: HtmlElement =
    val isShowingMembers = Var(false) // only matters on narrow screens, where there is not room for both
    val places = Places(state, texts, tell)
    div(
      cls := "app",
      headerTag(
        cls := "top",
        div(cls := "title", div(cls := "go", span(cls := "go-to", texts.goTo), places.openButton), status),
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
        MembersPanel(state, language, tell).element,
        // Only a new one when another leaf is shown, and not when someone joins.
        child <-- state.map(_.leaf.map(l => (l.id, l.audience))).distinct.map:
          case Some((leaf, audience)) => ChannelView(leaf, audience, state, language, tell).element
          case None                   => nothingHere,
      ),
      child.maybe <-- places.dialog,
      state.map(_.leaf.map(_.id)).distinct --> (_ => isShowingMembers.set(false)),
    )

  private def nothingHere = sectionTag(
    cls := "nothing",
    h2(texts.nothingHere),
    p(texts.nothingHereHow),
    button(cls := "main", tpe := "button", texts.goToMe, onClick --> (_ => tell(Input.GoTo(None)))),
  )

  private def showNotice(notice: Notice): HtmlElement =
    val text = texts.notice(notice)
    Dialog(Val(text), () => tell(Input.CloseNotice),
      p(text),
      button(cls := "main", tpe := "button", texts.close, onClick --> (_ => tell(Input.CloseNotice))),
    )

  private def showOffer(offer: Offer): HtmlElement =
    val text = texts.invitedBy(offer.by, Some(offer.path))
    Dialog(Val(text), () => tell(Input.DeclineOffer),
      p(text),
      p(cls := "muted", texts.offerHow),
      div(
        cls := "row",
        button(
          cls := "main", tpe := "button", texts.join,
          disabled <-- state.map(!_.isOnline).distinct,
          onClick --> (_ => tell(Input.AcceptOffer)),
        ),
        button(tpe := "button", texts.notNow, onClick --> (_ => tell(Input.DeclineOffer))),
      ),
    )

  private def showInvitation(invitation: Invitation): HtmlElement =
    val link = s"${dom.window.location.origin}/#invite=${invitation.code.value}"
    val isCopied = Var(false)
    val navigator = dom.window.navigator.asInstanceOf[js.Dynamic]
    val (title, how) = invitation.invitee match
      case Invitee.Person(name) => (texts.linkFor(name), texts.linkHow(name))
      case Invitee.Group(max)   => (texts.groupLink, texts.groupLinkHow(max))
      case Invitee.OwnClient    => (texts.clientLink, texts.clientLinkHow)
    val linkBox = input(readOnly := true, value := link, aria.label := title, onFocus --> (_.target.asInstanceOf[dom.HTMLInputElement].select()))
    Dialog(Val(title), () => tell(Input.CloseInvitation),
      h2(title),
      p(how),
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
            // The promise fails if the user changes their mind, which is fine.
            navigator.share(js.Dynamic.literal(url = link)).applyDynamic("catch")((_: js.Any) => ())
          })
        ),
        button(tpe := "button", texts.close, onClick --> (_ => tell(Input.CloseInvitation))),
      ),
    )
