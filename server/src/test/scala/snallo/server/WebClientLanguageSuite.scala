package snallo.server

/** The languages of the web client, and the settings where the user chooses one. */
class WebClientLanguageSuite extends BrowserSuite:

  private def option(code: String) = s".box input[value='$code']"

  browserTest("chooseLanguage: the web browser decides until the user chooses, also before joining"): f =>
    import f.*
    def language(tab: browser.Tab) = tab.eval("document.documentElement.lang").str
    val link = server.adminLink("Alma")
    server.start()
    val client = browser.newClient(390, 844, isPhone = true, languages = "sv-SE,sv,en")
    val alma = client.open(link)
    alma.waitForText("Välkommen till snallo")
    assertEquals(language(alma), "sv")
    alma.savePicture("join-narrow-swedish")

    alma.click(".open-settings")
    alma.waitForText("Samma som webbläsaren (Svenska)")
    assert(alma.isTrue(s"document.querySelector(\"${option("")}\").checked"))
    alma.click(option("en"))
    alma.waitForText("Welcome to snallo")
    assertEquals(language(alma), "en")
    alma.waitForText("Same as the web browser (Svenska)") // the box is still open, and has changed too
    assert(alma.isTrue(s"document.activeElement == document.querySelector(\"${option("en")}\")"), "the focus is lost")
    alma.savePicture("settings-narrow")
    alma.press("Escape", 27)
    alma.waitFor("!document.querySelector('.box')")

    alma.reload()
    alma.waitForText("Welcome to snallo")
    alma.write(".join input[name=name]", "Alma")
    alma.click(".front button.main")
    alma.waitForText("Connected")
    say(alma, "hej")
    waitForTexts(alma, "hej")
    alma.write("textarea", "ett utkast")
    def day = alma.eval("document.querySelector('.day').textContent").str
    val englishDay = day
    assert(englishDay.contains("day"), englishDay)

    alma.click(".open-settings")
    alma.click(option("")) // follow the web browser again
    alma.waitForText("Ansluten")
    alma.click(".box button.main")
    alma.waitFor("!document.querySelector('.box')")
    waitForTexts(alma, "hej")
    assert(day.contains("dag"), day)
    val time = alma.eval("document.querySelector('.time').textContent").str
    assert(time.matches("\\d\\d:\\d\\d"), time) // not PM
    assertEquals(alma.eval("document.querySelector('textarea').value").str, "ett utkast")
    assertEquals(alma.eval("localStorage.getItem('snallo.language')"), ujson.Null)

    val stranger = browser.newClient(390, 844, languages = "fr-FR,fr").open(s"http://localhost:${server.port}/")
    stranger.waitForText("You need an invitation") // we have no French

  browserTest("narrowAndWide: everything fits in Swedish too, and so do the settings"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(1280, 800, languages = "sv-SE,sv"), link, connected = "Ansluten")
    say(alma, "En vanlig mening som är lite längre, så att den behöver flera rader på en telefon. " * 3)
    waitForTexts(alma, ("En vanlig mening som är lite längre, så att den behöver flera rader på en telefon. " * 3).trim)
    def showAll(name: String, isNarrow: Boolean): Unit =
      fits(alma, name)
      alma.savePicture(s"swedish-$name")
      alma.click(".open-settings")
      alma.waitForText("Inställningar")
      fits(alma, s"$name, settings")
      alma.savePicture(s"swedish-$name-settings")
      alma.press("Escape", 27)
      alma.waitFor("!document.querySelector('.box')")
      if isNarrow then
        alma.click(".show-members")
        fits(alma, s"$name, members")
        alma.savePicture(s"swedish-$name-members")
        alma.click(".show-members")
    for (name, width, height) <- Seq(("tiny", 320, 480), ("phone", 390, 844), ("wide", 1600, 900)) do
      alma.resize(width, height)
      alma.setDark(name == "phone")
      showAll(name, isNarrow = width < 700)
    server.stop()
    alma.waitForText("Inte ansluten")
    alma.resize(320, 480)
    fits(alma, "tiny, offline")
    alma.savePicture("swedish-tiny-offline")
