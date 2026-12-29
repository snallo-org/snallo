package snallo.web

import snallo.InviteCode
import com.raquo.laminar.api.L.*
import org.scalajs.dom
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}

/** The links that let people in, such as https://app.example.org/#invite=kX3v
  *
  * A link often opens in a small web browser inside another app, such as a chat, which shares nothing with the usual one.
  * So it can be copied before it is used, and pasted on the first page in the right web browser.
  */
object InviteLink:
  def apply(code: InviteCode): String = s"${dom.window.location.origin}/#invite=${code.value}"

  /** Some apps write the # in another way. There can be other text around the link. */
  private val Pattern = "(?:#|%23)invite=([A-Za-z0-9_-]+)".r.unanchored

  def codeIn(text: String): Option[InviteCode] = text match
    case Pattern(code) => Some(InviteCode(code))
    case _             => None

  /** As if the link had been opened here. */
  private def open(code: InviteCode): Unit =
    val hash = s"#invite=${code.value}"
    // When it changes, the page is loaded again: see Main.
    if dom.window.location.hash == hash then dom.window.location.reload() else dom.window.location.hash = hash

  /** For the first page. */
  def pasteForm(texts: Texts): HtmlElement =
    val text = Var("")
    val code = text.signal.map(codeIn)
    sectionTag(
      cls := "paste-link",
      h2(texts.haveLink),
      form(
        p(cls := "muted", texts.haveLinkHow),
        input(
          nameAttr := "link", autoComplete := "off", autoCapitalize := "none", spellCheck := false,
          placeholder := texts.pasteHere, aria.label := texts.pasteHere,
          controlled(value <-- text, onInput.mapToValue --> text),
        ),
        child.maybe <-- text.signal.combineWith(code).map((t, c) => Option.when(t.trim.nonEmpty && c.isEmpty)(p(cls := "problem", role := "alert", texts.notALink))),
        button(tpe := "submit", texts.useLink, disabled <-- code.map(_.isEmpty)),
        onSubmit.preventDefault.compose(_.withCurrentValueOf(code)) --> ((_, c) => c.foreach(open)),
      ),
    )

  /** For someone who has opened a link, but in the wrong web browser. It has to be seen before the button for joining. */
  def wrongPlace(code: InviteCode, texts: Texts): HtmlElement =
    val link = InviteLink(code)
    val cannotCopy = Var(false)
    div(
      cls := "wrong-place",
      p(texts.joinWhere(dom.window.location.host)),
      child <-- cannotCopy.signal.map: isImpossible =>
        if isImpossible then box(link, texts.copyLink) else copyButton(link, texts.copyLink, texts, () => cannotCopy.set(true)),
    )

  /** Where the user can select the link and copy it by hand. */
  def box(link: String, label: String): HtmlElement =
    input(readOnly := true, value := link, aria.label := label, onFocus --> (_.target.asInstanceOf[dom.HTMLInputElement].select()))

  /** @param onFail some web browsers inside other apps do not let a page copy anything */
  def copyButton(link: String, label: String, texts: Texts, onFail: () => Unit): HtmlElement =
    val isCopied = Var(false)
    button(
      tpe := "button", cls := "copy",
      child.text <-- isCopied.signal.map(if _ then texts.copied else label),
      onClick --> { _ =>
        val clipboard = dom.window.navigator.asInstanceOf[js.Dynamic].clipboard
        Future.unit.flatMap(_ => clipboard.writeText(link).asInstanceOf[js.Promise[Unit]].toFuture).onComplete:
          case Success(_) => isCopied.set(true)
          case Failure(_) => onFail()
      },
    )
