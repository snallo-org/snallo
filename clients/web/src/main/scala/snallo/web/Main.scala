package snallo.web

import snallo.{Build, InviteCode, Path}
import snallo.client.{Access, ClientRunner, ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}
import org.scalajs.dom
import scala.scalajs.js

/** Connects the client to the web browser. */
object Main:
  def main(args: Array[String]): Unit =
    val state = Var(ClientState())
    val client = ClientRunner(webSocketAddress, BrowserStore, onChange = state.set(_), onForgetLink = forgetLink, onNewBuild = loadAgain)

    val place = dom.document.getElementById("app")
    place.textContent = ""
    render(place, div(
      height := "100%",
      child <-- Settings.language.map(View(state.signal, _, client.receive).element),
      child.maybe <-- Settings.dialog(state.signal, client.receive),
      state.signal.map(s => shownPath(s).map(_ -> s.leaf.fold(Seq.empty)(_.earlierPaths))).distinct --> (_.foreach(showInAddress)),
      state.signal.map(_.nbrOfUnread).distinct --> (n => dom.document.title = if n > 0 then s"($n) snallo" else "snallo"),
      Settings.language --> (l => dom.document.documentElement.setAttribute("lang", l.code)),
    ))

    def wakeUp(): Unit = client.receive(Input.WokeUp)
    dom.document.addEventListener("visibilitychange", _ => if dom.document.visibilityState == dom.VisibilityState.visible then wakeUp())
    dom.window.addEventListener("online", (_: dom.Event) => wakeUp())
    // A link that is opened in a tab that already shows snallo does not load the page again by itself.
    dom.window.addEventListener("hashchange", (_: dom.Event) => if inviteCode.isDefined then dom.window.location.reload())

    dom.window.addEventListener("popstate", (_: dom.Event) => client.receive(Input.GoTo(pathInAddress)))

    followKeyboard()
    client.start(inviteCode, pathInAddress)

  private def pathInAddress: Option[Path] = Path.read(dom.window.location.pathname)

  private def shownPath(state: ClientState): Option[Path] = state.access match
    case _: Access.Joined if state.me.isDefined => state.leaf.map(_.path).orElse(state.place)
    case _                                      => None

  /** The button of the web browser for going back goes to the leaf before.
    * @param earlier other paths that the leaf has had
    */
  private def showInAddress(path: Path, earlier: Seq[Path]): Unit =
    val location = dom.window.location
    if location.pathname != path.text then
      // The user has not gone anywhere if the address was only that of the branch.
      if location.pathname == "/" || pathInAddress.exists(p => path.isIn(p) || earlier.contains(p)) then dom.window.history.replaceState(null, "", path.text + location.hash)
      else dom.window.history.pushState(null, "", path.text)

  /** On an iPhone the keyboard covers the page instead of making it lower, so the page has to be told how much is visible.
    * The web browser may also move the visible part down when a field gets the focus, before or after the keyboard has opened.
    * Otherwise it only moves when the user drags the page past its end. The web browser moves it back by itself, and the page would
    * shake if we did that too.
    */
  private def followKeyboard(): Unit =
    val visible = dom.window.asInstanceOf[js.Dynamic].visualViewport
    if !js.isUndefined(visible) then
      def update(isResized: Boolean): Unit =
        val isZoomed = (visible.scale.asInstanceOf[Double] - 1).abs > 0.01
        val style = dom.document.documentElement.asInstanceOf[js.Dynamic].style
        if isZoomed then
          style.removeProperty("--visible-height")
          style.removeProperty("--visible-top")
        else
          style.setProperty("--visible-height", s"${visible.height}px")
          style.setProperty("--visible-top", if isWriting then s"${visible.offsetTop}px" else "0px")
          // The channels fit in what is visible, but other pages can be long, and then it is the user who scrolls.
          if isResized || isWriting && dom.document.querySelector(".app") != null then dom.window.scrollTo(0, 0)
          if isResized then showField()
      val onResize: js.Function1[js.Any, Unit] = _ => update(isResized = true)
      val onScroll: js.Function1[js.Any, Unit] = _ => update(isResized = false)
      visible.addEventListener("resize", onResize)
      visible.addEventListener("scroll", onScroll)

  /** The focus is in a field that opens the keyboard of a phone. */
  private def isWriting: Boolean =
    Option(dom.document.activeElement).exists(_.matches("textarea, input:not([type=radio])"))

  /** Above the keyboard a box can be lower than what is in it. Then the field where the user writes is moved to the middle of the box.
    * Only the box is scrolled, and not the page, as `scrollIntoView` may do.
    */
  private def showField(): Unit =
    for
      field <- Option(dom.document.activeElement)
      box <- Option(field.closest(".box"))
    do
      val (inside, around) = (field.getBoundingClientRect(), box.getBoundingClientRect())
      box.scrollTop += (inside.top + inside.bottom) / 2 - (around.top + around.bottom) / 2

  private var isGoingToLoadAgain = false

  /** Only once for each build, so that it does not go on for ever if the web browser still gets the old client. What the user is
    * writing in a channel is saved all the time, but not what is written in a form or a dialog, so that has to be finished first.
    */
  private def loadAgain(build: Option[String]): Unit =
    val change = s"${Build.Id} ${build.getOrElse("")}"
    if !isGoingToLoadAgain && BrowserStore.isFirstTime(change) then
      isGoingToLoadAgain = true
      loadWhenReady()

  /** Asks for the page only once: to ask again before it has come makes the web browser start from the beginning, for ever if the network is slow. */
  private def loadWhenReady(): Unit =
    js.timers.setTimeout(1000)(if isFillingInForm then loadWhenReady() else dom.window.location.reload())

  private def isFillingInForm: Boolean =
    dom.document.querySelector(".box, .join") != null || dom.document.activeElement.isInstanceOf[dom.HTMLInputElement]

  private def webSocketAddress: String =
    val location = dom.window.location
    s"${if location.protocol == "https:" then "wss:" else "ws:"}//${location.host}/ws"

  private def inviteCode: Option[InviteCode] =
    InviteLink.codeIn(dom.window.location.hash)

  /** Also removes the code from the history of the web browser. */
  private def forgetLink(): Unit =
    if inviteCode.isDefined then dom.window.history.replaceState(null, "", dom.window.location.pathname)
