package snallo.server

/** What is shown, and where it ends up on the screen. */
class WebClientLayoutSuite extends BrowserSuite:

  browserTest("savedHistory: a long history opens at the end, and earlier snalls can be shown without jumping"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val client = browser.newClient(390, 700, isPhone = true)
    val alma = join(client, link)
    create(alma, "family")
    waitForPlace(alma, "/snallian/alma/family")
    def distance = alma.eval("(() => { const l = document.querySelector('.log'); return l.scrollHeight - l.scrollTop - l.clientHeight })()").num
    say(alma, "nr 1")
    waitForTexts(alma, "nr 1")
    val rest = 2 to 130
    server.stop()
    // Written straight to the file, as if by the server, since that is quicker.
    val file = java.nio.file.Files.list(server.dir).filter(p => p.getFileName.toString.startsWith("leaf-") && java.nio.file.Files.size(p) > 0).findFirst.get
    val first = java.nio.file.Files.readString(file)
    java.nio.file.Files.writeString(file, first + rest.map: n =>
      first.replace("\"nr\":1,", s"\"nr\":$n,").replace("nr 1", s"nr $n").replaceFirst("\"sendId\":\"", s"\"sendId\":\"$n-")
    .mkString)
    server.start()
    alma.waitForText("nr 130")
    alma.reload()
    alma.waitForText("nr 130")
    alma.waitFor("document.querySelectorAll('.snall').length == 50")
    TestBrowser.waitUntil("the log is at the end")(distance < 2)

    alma.click("textarea")
    for word <- 1 to 40 do alma.command("Input.insertText")("text" -> s"word $word ") // the box grows line by line
    alma.eval("new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)))")
    assert(distance < 2, s"the log is $distance from the end while writing")
    assert(alma.isTrue("!document.querySelector('.newer')"))
    alma.eval("(() => { const t = document.querySelector('textarea'); t.select(); document.execCommand('delete') })()")

    alma.eval("document.querySelector('.log').scrollTop = 0")
    TestBrowser.waitUntil("the page has noticed")(distance > 500)
    val topBefore = alma.eval("[...document.querySelectorAll('.snall')].find(e => e.textContent.includes('nr 81')).getBoundingClientRect().y").num
    alma.click(".earlier")
    alma.waitFor("document.querySelectorAll('.snall').length == 100")
    Thread.sleep(300)
    val topAfter = alma.eval("[...document.querySelectorAll('.snall')].find(e => e.textContent.includes('nr 81')).getBoundingClientRect().y").num
    assert((topAfter - topBefore).abs < 60, s"$topBefore $topAfter")

    // A new snall does not disturb someone who is reading earlier ones.
    val bo = join(browser.newClient(1280, 800), { alma.click(".show-members"); val l = invite(alma, "Bo"); alma.click(".show-members"); l }, "Bo")
    say(bo, "nytt")
    alma.waitForText("New snalls")
    assert(distance > 500)
    alma.savePicture("earlier-narrow")
    alma.click(".newer")
    TestBrowser.waitUntil("the log is at the end")(distance < 2)
    alma.waitFor("!document.querySelector('.newer')")
    say(bo, "ännu ett")
    alma.waitForText("ännu ett")
    TestBrowser.waitUntil("the log is at the end")(distance < 2)

  browserTest("settingsShake: without a keyboard nothing is moved when the user drags the page past its end on an iPhone"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(390, 844, isPhone = true), link)
    alma.click(".open-settings")
    alma.waitFor("!!document.querySelector('.box')")
    alma.eval("window.nbrOfScrolls = 0; window.scrollTo = () => { window.nbrOfScrolls += 1 }")
    def top = alma.eval("document.querySelector('.box').getBoundingClientRect().top").num
    val before = top
    for offset <- Seq(6, 14, 9, -5, 0) do
      alma.imitateVisible("offsetTop", offset, "scroll")
      assertEquals(top, before, s"$offset")
    assertEquals(alma.eval("window.nbrOfScrolls").num, 0.0)
    // With the focus in a field the box follows, see editAboveKeyboard.
    alma.eval("document.querySelector('.mail input').focus()")
    alma.imitateVisible("height", 420, "resize")
    alma.imitateVisible("offsetTop", 200, "scroll")
    alma.waitFor("(r => r.top >= 200 && r.bottom <= 620)(document.querySelector('.box').getBoundingClientRect())")
    alma.eval("document.activeElement.blur()")
    alma.stopImitatingVisible()
    assertEquals(top, before)

  browserTest("scrollBehindBox: what is behind a box stays where it is when the user drags the box, but a high box can be scrolled"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(390, 844, isPhone = true), link)
    /** If the web browser may scroll when a finger moves. Chrome never scrolls what is behind, as Safari does, so the event is looked at instead. */
    def canDrag(selector: String, nbrOfFingers: Int = 1): Boolean = alma.isTrue(s"""(() => {
      const target = document.querySelector('$selector')
      const touches = Array.from({ length: $nbrOfFingers }, (_, i) => new Touch({ identifier: i, target, clientX: 100, clientY: 100 + i }))
      return target.dispatchEvent(new TouchEvent('touchmove', { bubbles: true, cancelable: true, touches }))
    })()""")
    assert(canDrag("#app"))
    alma.click(".open-settings")
    alma.waitFor("!!document.querySelector('.box')")
    for selector <- Seq(".notice", ".box", ".box label") do assert(!canDrag(selector), selector)
    assert(canDrag(".box", nbrOfFingers = 2), "zooming")
    alma.resize(390, 300, isPhone = true)
    alma.waitFor("(b => b.scrollHeight > b.clientHeight)(document.querySelector('.box'))")
    for selector <- Seq(".box", ".box label") do assert(canDrag(selector), s"$selector in a high box")
    assert(!canDrag(".notice"), "outside a high box")

  browserTest("narrowAndWide: everything fits without scrolling sideways, on small and large screens"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(1280, 800), link, "Alma Beatrice Cecilia Davidsson")
    create(alma, "en_kanal_med_ett_langt_namn_123")
    alma.waitForText("en_kanal_med_ett_langt_namn_12")
    say(alma, "https://example.org/" + "long" * 60)
    say(alma, "En vanlig mening som är lite längre, så att den behöver flera rader på en telefon. " * 3)
    say(alma, "مرحبا بالعالم")
    alma.waitFor("document.querySelectorAll('.snall:not(.waiting)').length == 3")
    alma.write("textarea", "en\nrad\ntill")
    for (name, width, height) <- Seq(("tiny", 320, 480), ("phone", 390, 844), ("tablet", 820, 1180), ("wide", 1600, 900)) do
      alma.resize(width, height)
      alma.setDark(name == "phone")
      fits(alma, name)
      alma.savePicture(s"size-$name")
      alma.click(".place")
      alma.waitFor("!!document.querySelector('.places button')")
      fits(alma, s"$name, places")
      alma.savePicture(s"size-$name-places")
      alma.press("Escape", 27)
      alma.waitFor("!document.querySelector('.box')")
      if width < 700 then
        alma.click(".show-members")
        fits(alma, s"$name, members")
        alma.savePicture(s"size-$name-members")
        alma.write(".members form input", "Bo")
        alma.click(".members form button")
        alma.waitFor("!!document.querySelector('.box')")
        fits(alma, s"$name, link")
        alma.savePicture(s"size-$name-link")
        alma.press("Escape", 27)
        alma.waitFor("!document.querySelector('.box')")
        alma.click(".show-members")

  browserTest("narrowAndWide: the form for a new Snallian fits"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    for (language, code) <- Seq("sv-SE" -> "sv", "en-GB" -> "en") do
      val tab = browser.newClient(320, 480, isPhone = true, languages = language).open(link)
      tab.write(".join input[name=name]", "Alma Beatrice Cecilia Davidsson")
      tab.waitFor("!document.querySelector('.front button.main').disabled")
      val tooWide = tab.eval("document.documentElement.scrollWidth - innerWidth").num
      assertEquals(tooWide, 0.0)
      tab.savePicture(s"join-tiny-$code")
