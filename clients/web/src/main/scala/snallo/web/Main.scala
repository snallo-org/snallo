package snallo.web

import snallo.InviteCode
import snallo.client.{ClientRunner, ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom
import scala.scalajs.js

/** Connects the client to the web browser. */
object Main:
  private val InviteStart = "#invite="

  def main(args: Array[String]): Unit =
    val state = Var(ClientState())
    val client = ClientRunner(webSocketAddress, BrowserStore, onChange = state.set(_), onForgetLink = forgetLink)

    val place = dom.document.getElementById("app")
    place.textContent = ""
    render(place, div(
      height := "100%",
      child <-- Settings.language.map(View(state.signal, _, client.receive).element),
      child.maybe <-- Settings.dialog,
      Settings.language --> (l => dom.document.documentElement.setAttribute("lang", l.code)),
    ))

    def wakeUp(): Unit = client.receive(Input.WokeUp)
    dom.document.addEventListener("visibilitychange", _ => if dom.document.visibilityState == dom.VisibilityState.visible then wakeUp())
    dom.window.addEventListener("online", (_: dom.Event) => wakeUp())
    // A link that is opened in a tab that already shows snallo does not load the page again by itself.
    dom.window.addEventListener("hashchange", (_: dom.Event) => if inviteCode.isDefined then dom.window.location.reload())

    followKeyboard()
    client.start(inviteCode)

  /** On an iPhone the keyboard covers the page instead of making it lower, so the page has to be told how much is visible. */
  private def followKeyboard(): Unit =
    val visible = dom.window.asInstanceOf[js.Dynamic].visualViewport
    if !js.isUndefined(visible) then
      val update: js.Function1[js.Any, Unit] = _ =>
        val isZoomed = (visible.scale.asInstanceOf[Double] - 1).abs > 0.01
        val style = dom.document.documentElement.asInstanceOf[js.Dynamic].style
        if isZoomed then style.removeProperty("--visible-height")
        else
          style.setProperty("--visible-height", s"${visible.height}px")
          dom.window.scrollTo(0, 0)
      visible.addEventListener("resize", update)

  private def webSocketAddress: String =
    val location = dom.window.location
    s"${if location.protocol == "https:" then "wss:" else "ws:"}//${location.host}/ws"

  private def inviteCode: Option[InviteCode] =
    Some(dom.window.location.hash).filter(_.startsWith(InviteStart)).map(_.drop(InviteStart.length)).filter(_.nonEmpty).map(InviteCode(_))

  /** Also removes the code from the history of the web browser. */
  private def forgetLink(): Unit =
    if inviteCode.isDefined then dom.window.history.replaceState(null, "", dom.window.location.pathname)
