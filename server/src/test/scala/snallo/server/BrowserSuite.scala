package snallo.server

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.Duration

/** For system tests in a real web browser. They are skipped if Chrome or Chromium is not installed. */
abstract class BrowserSuite extends munit.FunSuite:

  override val munitTimeout = Duration(90, TimeUnit.SECONDS)

  protected class Setup(val server: TestServer, val browser: TestBrowser):
    def join(device: browser.Device, link: String, connected: String = "Connected"): browser.Tab =
      val tab = device.open(link)
      tab.click(".front button.main")
      tab.waitForText(connected)
      tab

    /** What the box with a new link says. */
    def takeLink(tab: browser.Tab): String =
      tab.waitFor("!!document.querySelector('.box input')")
      val link = tab.eval("document.querySelector('.box input').value").str
      tab.press("Escape", 27)
      tab.waitFor("!document.querySelector('.box')")
      link

    def invite(tab: browser.Tab, name: String): String =
      tab.write(".members form input", name)
      tab.click(".members form button")
      takeLink(tab)

    def say(tab: browser.Tab, text: String): Unit =
      tab.write("textarea", text)
      tab.click(".write button[type=submit]")

    def texts(tab: browser.Tab): Seq[String] =
      tab.eval("[...document.querySelectorAll('.message:not(.waiting) .text')].map(e => e.textContent)").arr.map(_.str).toSeq

    def waitForTexts(tab: browser.Tab, expected: String*): Unit =
      try TestBrowser.waitUntil(expected.toString)(texts(tab) == expected)
      catch case _: munit.FailExceptionLike[?] => assertEquals(texts(tab), expected)

    /** Fails if something is outside the screen. */
    def fits(tab: browser.Tab, what: String): Unit =
      tab.eval("new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)))")
      val tooWide = tab.eval("[...document.querySelectorAll('*')].filter(e => e.scrollWidth > e.clientWidth + 1 && !['INPUT', 'SPAN'].includes(e.tagName) && e.clientWidth > 0 || e.getBoundingClientRect().right > innerWidth + 1).map(e => e.tagName + '.' + e.className)")
      assertEquals(tooWide, ujson.Arr(), what)
      assert(tab.isTrue("document.documentElement.scrollHeight <= innerHeight"), what)

  private val fixture = FunFixture[Option[Setup]](
    setup = _ => TestBrowser.find.map(chrome => Setup(TestServer(), TestBrowser(chrome))),
    teardown = _.foreach: f =>
      try f.browser.close() finally f.server.delete(),
  )

  protected def browserTest(name: String)(body: Setup => Unit)(using munit.Location): Unit =
    fixture.test(name): found =>
      assume(found.isDefined, "Chrome is not installed")
      body(found.get)
      assertEquals(found.get.browser.problems, Vector.empty)
