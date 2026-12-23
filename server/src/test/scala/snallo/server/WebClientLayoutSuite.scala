package snallo.server

/** What is shown, and where it ends up on the screen. */
class WebClientLayoutSuite extends BrowserSuite:

  browserTest("savedHistory: a long history opens at the end, and earlier messages can be shown without jumping"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val device = browser.newDevice(390, 700, isPhone = true)
    val alma = join(device, link)
    def distance = alma.eval("(() => { const l = document.querySelector('.log'); return l.scrollHeight - l.scrollTop - l.clientHeight })()").num
    say(alma, "nr 1")
    waitForTexts(alma, "nr 1")
    val rest = 2 to 130
    server.stop()
    // Written straight to the file, as if by the server, since that is quicker.
    val file = java.nio.file.Files.list(server.dir).filter(_.getFileName.toString.startsWith("channel-")).findFirst.get
    val first = java.nio.file.Files.readString(file)
    java.nio.file.Files.writeString(file, first + rest.map: n =>
      first.replace("\"nr\":1,", s"\"nr\":$n,").replace("nr 1", s"nr $n").replaceFirst("\"sendId\":\"", s"\"sendId\":\"$n-")
    .mkString)
    server.start()
    alma.waitForText("nr 130")
    alma.reload()
    alma.waitForText("nr 130")
    alma.waitFor("document.querySelectorAll('.message').length == 50")
    TestBrowser.waitUntil("the log is at the end")(distance < 2)

    alma.click("textarea")
    for word <- 1 to 40 do alma.command("Input.insertText")("text" -> s"word $word ") // the box grows line by line
    alma.eval("new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)))")
    assert(distance < 2, s"the log is $distance from the end while writing")
    assert(alma.isTrue("!document.querySelector('.newer')"))
    alma.eval("(() => { const t = document.querySelector('textarea'); t.select(); document.execCommand('delete') })()")

    alma.eval("document.querySelector('.log').scrollTop = 0")
    TestBrowser.waitUntil("the page has noticed")(distance > 500)
    val topBefore = alma.eval("[...document.querySelectorAll('.message')].find(e => e.textContent.includes('nr 81')).getBoundingClientRect().y").num
    alma.click(".earlier")
    alma.waitFor("document.querySelectorAll('.message').length == 100")
    Thread.sleep(300)
    val topAfter = alma.eval("[...document.querySelectorAll('.message')].find(e => e.textContent.includes('nr 81')).getBoundingClientRect().y").num
    assert((topAfter - topBefore).abs < 60, s"$topBefore $topAfter")

    // A new message does not disturb someone who is reading earlier ones.
    val bo = join(browser.newDevice(1280, 800), { alma.click(".show-members"); val l = invite(alma, "Bo"); alma.click(".show-members"); l })
    say(bo, "nytt")
    alma.waitForText("New messages")
    assert(distance > 500)
    alma.savePicture("earlier-narrow")
    alma.click(".newer")
    TestBrowser.waitUntil("the log is at the end")(distance < 2)
    alma.waitFor("!document.querySelector('.newer')")
    say(bo, "ännu ett")
    alma.waitForText("ännu ett")
    TestBrowser.waitUntil("the log is at the end")(distance < 2)

  browserTest("narrowAndWide: everything fits without scrolling sideways, on small and large screens"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newDevice(1280, 800), link)
    say(alma, "https://example.org/" + "long" * 60)
    say(alma, "En vanlig mening som är lite längre, så att den behöver flera rader på en telefon. " * 3)
    say(alma, "مرحبا بالعالم")
    alma.waitFor("document.querySelectorAll('.message:not(.waiting)').length == 3")
    alma.write("textarea", "en\nrad\ntill")
    def fits(what: String): Unit =
      alma.eval("new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)))")
      val tooWide = alma.eval("[...document.querySelectorAll('*')].filter(e => e.scrollWidth > e.clientWidth + 1 && !['INPUT', 'SPAN'].includes(e.tagName) && e.clientWidth > 0 || e.getBoundingClientRect().right > innerWidth + 1).map(e => e.tagName + '.' + e.className)")
      assertEquals(tooWide, ujson.Arr(), what)
      assert(alma.isTrue("document.documentElement.scrollHeight <= innerHeight"), what)
    for (name, width, height) <- Seq(("tiny", 320, 480), ("phone", 390, 844), ("tablet", 820, 1180), ("wide", 1600, 900)) do
      alma.resize(width, height)
      alma.setDark(name == "phone")
      fits(name)
      alma.savePicture(s"size-$name")
      if width < 700 then
        alma.click(".show-members")
        fits(s"$name, members")
        alma.savePicture(s"size-$name-members")
        alma.write(".members form input", "Bo")
        alma.click(".members form button")
        alma.waitFor("!!document.querySelector('.box')")
        fits(s"$name, link")
        alma.savePicture(s"size-$name-link")
        alma.press("Escape", 27)
        alma.waitFor("!document.querySelector('.box')")
        alma.click(".show-members")
