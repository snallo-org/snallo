package snallo.web

import snallo.*
import snallo.client.{ClientState, Input, WayBack}
import com.raquo.laminar.api.L.{Input as _, *}

/** Where the user tells snallo about a mail address, and uses it to get back in. */
class MailForms(state: Signal[ClientState], language: Language, tell: Input => Unit):
  private val texts = language.texts
  private val isOffline = state.map(!_.isOnline).distinct

  /** For the settings of someone who is inside. */
  def ownAddress: HtmlElement =
    val step = state.map(s => (s.mail, s.mailToConfirm)).distinct
    sectionTag(
      cls := "mail",
      h3(texts.mail),
      child <-- step.map:
        case (_, Some(address)) => codeForm(address)
        case (Some(address), _) => known(address)
        case _                  => addressForm(texts.mailHow, texts.sendCode, isOffline)(a => tell(Input.SetMail(a, language.code))),
      child.maybe <-- state.map(_.mailProblem).distinct.map(_.map(reason => p(role := "alert", cls := "problem", texts.mailProblem(reason)))),
    )

  private def known(address: String) = div(
    p(b(address)),
    p(cls := "muted", texts.mailKnown),
    button(cls := "remove-mail", tpe := "button", texts.removeMail, disabled <-- isOffline, onClick --> (_ => tell(Input.RemoveMail))),
  )

  private def codeForm(address: String) =
    val code = Var("")
    form(
      p(texts.codeSent(address)),
      input(
        nameAttr := "code", placeholder := texts.mailCode, aria.label := texts.mailCode,
        inputMode := "numeric", autoComplete := "one-time-code", maxLength := Protocol.MailCodeLength,
        controlled(value <-- code, onInput.mapToValue.map(_.filter(_.isDigit)) --> code),
      ),
      div(
        cls := "row",
        button(
          cls := "main", tpe := "submit", texts.confirm,
          disabled <-- code.signal.combineWith(isOffline).map((c, isOffline) => c.length != Protocol.MailCodeLength || isOffline),
        ),
        button(tpe := "button", texts.cancel, onClick --> (_ => tell(Input.ForgetMailCode))),
      ),
      onSubmit.preventDefault --> (_ => tell(Input.ConfirmMail(code.now()))),
    )

  private def addressForm(how: String, send: String, isWaiting: Signal[Boolean])(use: String => Unit) =
    val address = Var("")
    val typed = address.signal.map(_.trim)
    form(
      p(cls := "muted", how),
      input(
        tpe := "email", nameAttr := "email", placeholder := texts.mailAddress, aria.label := texts.mailAddress, autoComplete := "email",
        controlled(value <-- address, onInput.mapToValue --> address),
      ),
      button(tpe := "submit", send, disabled <-- typed.combineWith(isWaiting).map((a, isWaiting) => isWaiting || !Validate.isMailAddress(a))),
      onSubmit.preventDefault.compose(_.withCurrentValueOf(typed)) --> ((_, a) => use(a)),
    )

  /** For the first page, for someone who has lost all clients. */
  def wayBack: HtmlElement = sectionTag(
    cls := "way-back",
    h2(texts.wayBack),
    child <-- state.map(_.wayBack).distinct.map:
      case Some(WayBack.Asked(address)) => p(role := "status", texts.wayBackAsked(address))
      case Some(WayBack.Impossible)     => p(role := "status", texts.wayBackImpossible)
      case Some(_: WayBack.Asking)      => p(role := "status", child.text <-- state.map(_.link).map(texts.status).distinct)
      case None => addressForm(texts.wayBackHow, texts.sendLink, Val(false))(a => tell(Input.AskForWayBack(a, language.code))),
  )
