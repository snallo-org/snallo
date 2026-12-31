package snallo.web

import snallo.Build
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom

/** What the user has chosen in this client. */
object Settings:
  /** The languages of the web browser, with the best one first. */
  val preferred: Seq[String] = dom.window.navigator.languages.toSeq

  private val chosen = Var(BrowserStore.loadLanguage())
  private val isShown = Var(false)

  /** That of the web browser, until the user chooses another. */
  val language: Signal[Language] = chosen.signal.map(_.getOrElse(Language.best(preferred))).distinct

  /** @param language nothing means to follow the web browser */
  private def choose(language: Option[Language]): Unit =
    chosen.set(language)
    BrowserStore.saveLanguage(language)

  def openButton(texts: Texts): HtmlElement = button(
    cls := "open-settings", tpe := "button",
    aria.label := texts.settings,
    title := texts.settings,
    gear,
    onClick --> (_ => isShown.set(true)),
  )

  def dialog(state: Signal[ClientState], tell: Input => Unit): Signal[Option[HtmlElement]] =
    isShown.signal.distinct.map(Option.when(_)(newDialog(state, tell)))

  /** It stays when the language changes, so that the keyboard focus is not lost. */
  private def newDialog(state: Signal[ClientState], tell: Input => Unit): HtmlElement =
    val texts = language.map(_.texts)
    def close(): Unit = isShown.set(false)
    Dialog(texts.map(_.settings), close,
      h2(child.text <-- texts.map(_.settings)),
      fieldSet(
        legend(child.text <-- texts.map(_.chooseLanguage)),
        choice(None, texts.map(_.sameAsBrowser(Language.best(preferred).name))),
        Language.values.toSeq.map(l => choice(Some(l), Val(l.name))),
      ),
      child.maybe <-- state.map(s => s.me.isDefined && s.canMail).distinct.combineWith(language)
        .map((isPossible, l) => Option.when(isPossible)(MailForms(state, l, tell).ownAddress)),
      p(cls := "muted build", s"snallo ${Build.Id}"),
      button(cls := "main", tpe := "button", child.text <-- texts.map(_.close), onClick --> (_ => close())),
    )

  private def choice(language: Option[Language], text: Signal[String]): HtmlElement = label(
    input(
      tpe := "radio",
      nameAttr := "language",
      value := language.fold("")(_.code),
      checked <-- chosen.signal.map(_ == language),
      onChange --> (_ => choose(language)),
    ),
    span(child.text <-- text),
  )

  private def gear = svg.svg(
    svg.viewBox := "0 0 24 24",
    svg.g(
      svg.fill := "none",
      svg.stroke := "currentColor",
      svg.circle(svg.cx := "12", svg.cy := "12", svg.r := "5.5", svg.strokeWidth := "3"),
      svg.path(svg.strokeWidth := "3.6", svg.d := (0 until 8).map(tooth).mkString(" ")),
    ),
  )

  private def tooth(nr: Int): String =
    val angle = nr * math.Pi / 4
    def at(radius: Double) = f"${12 + radius * math.cos(angle)}%.2f ${12 + radius * math.sin(angle)}%.2f"
    s"M${at(6.5)} L${at(10)}"
