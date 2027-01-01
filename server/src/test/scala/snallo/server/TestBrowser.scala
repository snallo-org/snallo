package snallo.server

import java.net.URI
import java.net.http.{HttpClient, WebSocket}
import java.nio.file.{Files, Path}
import java.util.Base64
import java.util.concurrent.{CompletableFuture, CompletionStage, ConcurrentHashMap, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import munit.Assertions.fail

/** Chrome without a window, controlled over its debugging protocol: https://chromedevtools.github.io/devtools-protocol
  * It always uses a new temporary profile, and never the one of the person who runs the tests.
  */
class TestBrowser(chrome: Path) extends WebSocket.Listener:
  private val profile = Files.createTempDirectory("snallo-chrome")
  private val process = ProcessBuilder(
    chrome.toString, "--headless=new", "--remote-debugging-port=0", s"--user-data-dir=$profile", "--no-first-run",
    "--no-default-browser-check", "--disable-background-networking", "--disable-sync", "--disable-extensions",
    "--lang=en-GB", "about:blank",
  ).redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start()

  private val answers = ConcurrentHashMap[Int, CompletableFuture[ujson.Value]]()
  private val nextId = AtomicInteger(1)
  private val text = StringBuilder()

  /** Errors and refused scripts in all pages. */
  @volatile var problems: Vector[String] = Vector.empty

  private val socket: WebSocket =
    val portFile = profile.resolve("DevToolsActivePort")
    TestBrowser.waitUntil("Chrome has started")(Files.exists(portFile) && Files.readAllLines(portFile).size >= 2)
    val lines = Files.readAllLines(portFile)
    HttpClient.newHttpClient().newWebSocketBuilder()
      .buildAsync(URI.create(s"ws://127.0.0.1:${lines.get(0)}${lines.get(1)}"), this).get(10, TimeUnit.SECONDS)

  override def onText(ws: WebSocket, data: CharSequence, isLast: Boolean): CompletionStage[?] =
    text.append(data)
    if isLast then
      val message = ujson.read(text.result()).obj
      text.clear()
      message.get("id").foreach(id => answers.remove(id.num.toInt).complete(message))
      message.get("method").map(_.str).foreach:
        case "Runtime.exceptionThrown" => problems :+= message("params").render()
        case "Log.entryAdded" if message("params")("entry")("source").str == "security" => problems :+= message("params").render()
        case _ => ()
    ws.request(1)
    null

  def command(method: String, session: Option[String] = None)(parameters: (String, ujson.Value)*): ujson.Value =
    val id = nextId.getAndIncrement()
    val answer = CompletableFuture[ujson.Value]()
    answers.put(id, answer)
    val message = ujson.Obj("id" -> id, "method" -> method, "params" -> ujson.Obj.from(parameters))
    session.foreach(message("sessionId") = _)
    socket.synchronized(socket.sendText(message.render(), true).get(10, TimeUnit.SECONDS))
    val result = answer.get(20, TimeUnit.SECONDS).obj
    result.get("error").foreach(e => fail(s"$method: $e"))
    result("result")

  /** A client of its own: it shares no storage with the others. */
  def newClient(width: Int, height: Int, isPhone: Boolean = false, languages: String = "en-GB,en"): Client =
    new Client(command("Target.createBrowserContext")()("browserContextId").str, width, height, isPhone, languages)

  class Client(context: String, width: Int, height: Int, isPhone: Boolean, languages: String):
    def open(url: String): Tab =
      val target = command("Target.createTarget")("url" -> "about:blank", "browserContextId" -> context)("targetId").str
      val session = command("Target.attachToTarget")("targetId" -> target, "flatten" -> true)("sessionId").str
      val tab = Tab(session)
      for domain <- Seq("Page", "Runtime", "Log", "Network") do tab.command(s"$domain.enable")()
      tab.command("Network.setUserAgentOverride")("userAgent" -> tab.eval("navigator.userAgent"), "acceptLanguage" -> languages)
      tab.command("Emulation.setFocusEmulationEnabled")("enabled" -> true) // each client has a user of its own
      tab.resize(width, height, isPhone)
      tab.go(url)
      tab

  class Tab(session: String):
    def command(method: String)(parameters: (String, ujson.Value)*): ujson.Value =
      TestBrowser.this.command(method, Some(session))(parameters*)

    /** Return when the old page is gone, so that a test does not look at it by mistake. */
    def go(url: String): Unit = replacePage(command("Page.navigate")("url" -> url))
    def reload(): Unit = replacePage(command("Page.reload")())
    private def replacePage(action: => Unit): Unit =
      eval("window.isOldPage = true")
      action
      waitFor("!window.isOldPage && document.readyState == 'complete'")

    def resize(width: Int, height: Int, isPhone: Boolean = false): Unit =
      command("Emulation.setDeviceMetricsOverride")(
        "width" -> width, "height" -> height, "deviceScaleFactor" -> 1, "mobile" -> isPhone)
      command("Emulation.setTouchEmulationEnabled")("enabled" -> isPhone)

    /** As when the keyboard of an iPhone opens: it changes what is visible of the page (`visualViewport`), and not the size of the page. */
    def imitateVisible(property: String, value: Int, event: String): Unit =
      eval(s"Object.defineProperty(visualViewport, '$property', { value: $value, configurable: true }); visualViewport.dispatchEvent(new Event('$event'))")
    def stopImitatingVisible(): Unit =
      eval("delete visualViewport.height; delete visualViewport.offsetTop; visualViewport.dispatchEvent(new Event('resize'))")

    /** How long it takes at least to get an answer over the network. */
    def setLatency(millis: Int): Unit = command("Network.emulateNetworkConditions")(
      "offline" -> false, "latency" -> millis, "downloadThroughput" -> -1, "uploadThroughput" -> -1)

    def setDark(isDark: Boolean): Unit = command("Emulation.setEmulatedMedia")(
      "features" -> ujson.Arr(ujson.Obj("name" -> "prefers-color-scheme", "value" -> (if isDark then "dark" else "light"))))

    /** The value of an expression in JavaScript. */
    def eval(js: String): ujson.Value =
      val answer = command("Runtime.evaluate")("expression" -> js, "returnByValue" -> true, "awaitPromise" -> true).obj
      answer.get("exceptionDetails").foreach(e => fail(s"$js: $e"))
      answer("result").obj.getOrElse("value", ujson.Null)

    def isTrue(js: String): Boolean = eval(js) == ujson.True
    def waitFor(js: String): Unit =
      // While a page is being replaced there may be nothing to ask.
      def isTrueNow = try isTrue(s"!!($js)") catch case _: munit.FailExceptionLike[?] => false
      try TestBrowser.waitUntil(js)(isTrueNow)
      catch case e: munit.FailExceptionLike[?] => fail(s"${e.getMessage}. The page says: ${pageText}")

    def pageText: String = eval("document.body.innerText").str
    def waitForText(text: String): Unit = waitFor(s"document.body.innerText.includes(${ujson.write(text)})")

    /** Click in the middle of an element, as a person does, so it does not work if something covers it. */
    def click(selector: String): Unit =
      val found = s"document.querySelector(${ujson.write(selector)})"
      waitFor(s"!!$found && !$found.disabled")
      eval(s"$found.scrollIntoView({block: 'nearest'})") // as a person does, if it is outside the screen
      val place = eval(s"(() => { const r = $found.getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2] })()").arr
      for kind <- Seq("mousePressed", "mouseReleased") do
        command("Input.dispatchMouseEvent")("type" -> kind, "x" -> place(0), "y" -> place(1), "button" -> "left", "clickCount" -> 1)

    def write(selector: String, text: String): Unit =
      click(selector)
      command("Input.insertText")("text" -> text)

    def press(key: String, code: Int, modifiers: Int = 0): Unit =
      val text = if key == "Enter" then Seq("text" -> ujson.Str("\r")) else Seq.empty
      val common = Seq[(String, ujson.Value)]("key" -> key, "code" -> key, "windowsVirtualKeyCode" -> code, "modifiers" -> modifiers)
      command("Input.dispatchKeyEvent")((Seq[(String, ujson.Value)]("type" -> "keyDown") ++ common ++ text)*)
      command("Input.dispatchKeyEvent")((Seq[(String, ujson.Value)]("type" -> "keyUp") ++ common)*)

    /** A picture for a human or an agent to look at. */
    def savePicture(name: String): Unit =
      val dir = Files.createDirectories(Path.of("target/pictures"))
      Files.write(dir.resolve(s"$name.png"), Base64.getDecoder.decode(command("Page.captureScreenshot")("format" -> "png")("data").str))

  def close(): Unit =
    process.descendants.forEach(p => { p.destroy(); () })
    process.destroy()
    if !process.waitFor(10, TimeUnit.SECONDS) then process.destroyForcibly().waitFor()
    // Its child processes may still be writing for a moment.
    TestBrowser.waitUntil("the profile is deleted"):
      try { TestServer.deleteAll(profile); true } catch case _: java.io.IOException => false

object TestBrowser:
  /** Chrome or Chromium, if it is installed. */
  def find: Option[Path] =
    val names = Seq("google-chrome", "google-chrome-stable", "chromium", "chromium-browser")
    val dirs = sys.env.getOrElse("PATH", "").split(java.io.File.pathSeparator).toSeq
    names.flatMap(n => dirs.map(Path.of(_, n))).find(Files.isExecutable(_))

  def waitUntil(what: String)(isDone: => Boolean): Unit =
    val end = System.nanoTime() + 15_000_000_000L
    while !isDone do
      if System.nanoTime() > end then fail(s"This never happened: $what")
      Thread.sleep(30)
