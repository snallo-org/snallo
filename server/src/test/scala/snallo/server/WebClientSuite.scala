package snallo.server

class WebClientSuite extends BrowserSuite:

  browserTest("noteToSelf: a new Snallian writes a note, and it is there after a restart"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(390, 844, isPhone = true, languages = "sv-SE"), link, "Åsa Öst", connected = "Ansluten")
    waitForPlace(alma, "/snallian/asaost/me")
    alma.waitForText("Det här är din egen kanal")
    assert(alma.isTrue("(e => e.scrollWidth <= e.clientWidth)(document.querySelector('.place .name'))"), "me is cut off")
    alma.savePicture("me-empty-swedish")
    say(alma, "köp mjölk")
    waitForTexts(alma, "köp mjölk")
    server.stop()
    server.start()
    alma.reload()
    waitForTexts(alma, "köp mjölk")
    alma.click(".show-members")
    alma.waitForText("Bara du. Ingen annan kan bjudas in hit.")
    assert(alma.isTrue("!document.querySelector('.members form')"))
    alma.savePicture("me-members-swedish")

  browserTest("chooseUserId: the userid follows the name, and gets a number if it is taken"): f =>
    import f.*
    val links = (1 to 2).map(_ => server.adminLink("Alma"))
    server.start()
    join(browser.newClient(390, 844), links(0), "Alma Al")
    val tab = browser.newClient(390, 844, isPhone = true).open(links(1))
    def userId = tab.eval("document.querySelector('input[name=userid]').value").str
    tab.waitForText("Your name")
    assert(tab.isTrue("document.querySelector('.front button.main').disabled"))
    tab.write("input[name=name]", "Alma Al")
    tab.waitForText("almaal2 is free")
    assertEquals(userId, "almaal2")
    tab.savePicture("join-suggestion")
    def replace(text: String) =
      tab.click("input[name=userid]")
      tab.eval("document.querySelector('input[name=userid]').select()")
      tab.command("Input.insertText")("text" -> text)
    replace("Admin")
    tab.waitForText("admin cannot be used")
    assert(tab.isTrue("document.querySelector('.front button.main').disabled"))
    replace("alma_1")
    tab.waitForText("alma_1 is free")
    replace("almaal")
    tab.click(".suggestion")
    tab.waitForText("almaal2 is free")
    tab.click(".front button.main")
    waitForPlace(tab, "/snallian/almaal2/me")

  browserTest("inviteToChannel, sendAndReceive, comeBackLater, linkWorksOnce: a family chats, and the server is restarted"): f =>
    import f.*
    val (almasLink, ciasLink) = (server.adminLink("Alma"), server.adminLink("Cia"))
    server.start()
    val (computer, phone) = (browser.newClient(1280, 800), browser.newClient(390, 844, isPhone = true))
    val alma = computer.open(almasLink)
    alma.waitForText("Welcome to snallo")
    alma.write(".join input[name=name]", "Alma")
    alma.waitForText("alma is free")
    alma.savePicture("join-wide")
    alma.click(".front button.main")
    waitForPlace(alma, "/snallian/alma/me")
    assertEquals(alma.eval("location.hash").str, "", "the code is still in the address")
    create(alma, "Familjen Öst")
    waitForPlace(alma, "/snallian/alma/familjen_ost")
    alma.waitForText("No snalls yet")
    val bosLink = invite(alma, "Bo")

    val bo = phone.open(bosLink)
    bo.waitForText("Alma invites you to /snallian/alma/familjen_ost")
    bo.savePicture("join-narrow")
    bo.write(".join input[name=name]", "Bo")
    bo.click(".front button.main")
    waitForPlace(bo, "/snallian/alma/familjen_ost")
    alma.waitFor("[...document.querySelectorAll('.members li')].some(e => e.textContent.includes('Bo'))")

    val cia = join(browser.newClient(1280, 800), ciasLink, "Cia") // already a Snallian when she gets a link
    cia.go(invite(alma, "Cia"))
    cia.waitForText("Alma invites you to /snallian/alma/familjen_ost")
    cia.savePicture("offer-wide")
    cia.click(".box button.main")
    waitForPlace(cia, "/snallian/alma/familjen_ost")

    say(alma, "Hej Bo! 😀")
    waitForTexts(bo, "Hej Bo! 😀")
    val nasty = "<img src=x onerror=alert(1)>\n<b>två rader</b>"
    say(bo, nasty)
    for tab <- Seq(alma, cia) do waitForTexts(tab, "Hej Bo! 😀", nasty)

    server.stop()
    alma.waitForText("Not connected")
    say(alma, "skrivet utan nät")
    alma.waitForText("Will be sent when you are connected")
    alma.savePicture("offline-wide")
    server.start()
    waitForTexts(bo, "Hej Bo! 😀", nasty, "skrivet utan nät")
    waitForTexts(alma, "Hej Bo! 😀", nasty, "skrivet utan nät")

    bo.reload() // the client is remembered, and so is the place and the history
    waitForTexts(bo, "Hej Bo! 😀", nasty, "skrivet utan nät")
    val eve = browser.newClient(390, 844, isPhone = true).open(bosLink)
    eve.waitForText("This link cannot be used")
    bo.savePicture("chat-narrow")
    alma.savePicture("chat-wide")

  browserTest("unreadElsewhere: a dot shows that there is something new in another channel, until it has been read on some client"): f =>
    import f.*
    val links = Seq("Alma", "Bo").map(server.adminLink)
    server.start()
    val alma = join(browser.newClient(390, 844, isPhone = true, languages = "sv-SE"), links(0), connected = "Ansluten")
    val computer = join(browser.newClient(1280, 800), links(1), "Bo")
    computer.click(".you button")
    val phone = joinAgain(browser.newClient(390, 844, isPhone = true), takeLink(computer))
    closeNewClient(computer)
    goTo(alma, "/snallo/help")
    for tab <- Seq(computer, phone) do assert(tab.isTrue("!document.querySelector('.place .dot') && document.title == 'snallo'"))
    for text <- Seq("ett", "två") do say(alma, text)
    waitForTexts(alma, "ett", "två")
    for tab <- Seq(computer, phone) do
      tab.waitFor("!!document.querySelector('.place .dot')")
      tab.waitFor("document.title == '(2) snallo'")
      tab.click(".place")
      tab.waitFor("document.querySelector('.places .unread')?.textContent == '2'")
    computer.savePicture("unread-wide")
    phone.savePicture("unread-narrow")
    phone.press("Escape", 27)
    goTo(phone, "/snallo/help")
    for tab <- Seq(computer, phone) do tab.waitFor("!document.querySelector('.place .dot, .unread') && document.title == 'snallo'")
    assert(alma.isTrue("!document.querySelector('.place .dot') && document.title == 'snallo'")) // one's own are not unread
    phone.click(".show-members") // the channel is not visible now
    say(alma, "tre")
    phone.waitFor("document.title == '(1) snallo'")
    phone.click(".show-members")
    phone.waitFor("document.title == 'snallo'")
    phone.eval("document.hasFocus = () => false") // the user is doing something in another window
    say(alma, "fyra")
    phone.waitFor("document.title == '(1) snallo'")
    computer.waitFor("!!document.querySelector('.place .dot')")
    phone.eval("delete document.hasFocus; window.dispatchEvent(new Event('focus'))")
    for tab <- Seq(phone, computer) do tab.waitFor("document.title == 'snallo'")

  browserTest("inviteGroup, topBranch: friends join a channel in a top branch with the same link, until it is closed"): f =>
    import f.*
    val (almasLink, bosLink) = (server.adminLink("Alma"), server.adminLink("Bo"))
    server.start()
    val alma = join(browser.newClient(1280, 800, languages = "sv-SE"), almasLink, connected = "Ansluten")
    server.stop()
    server.giveBranch("runtbord", "alma")
    server.start()
    alma.reload()
    alma.waitForText("Ansluten")
    alma.click(".place")
    alma.waitFor("document.querySelectorAll('.create option').length == 2")
    alma.eval("(s => { s.value = '/runtbord'; s.dispatchEvent(new Event('change', {bubbles: true})) })(document.querySelector('.create select'))")
    alma.write(".create input", "Nyår-2027")
    alma.waitForText("/runtbord/nyar-2027")
    alma.savePicture("new-channel-branch")
    alma.click(".create button")
    waitForPlace(alma, "/runtbord/nyar-2027")
    alma.click(".group button")
    alma.waitForText("Länk till en grupp")
    alma.savePicture("group-link")
    val link = takeLink(alma)
    alma.waitForText("0 av 40 har gått med")
    alma.click(".group .show-link")
    assertEquals(takeLink(alma), link)

    val cia = browser.newClient(390, 844, isPhone = true).open(link)
    cia.waitForText("Alma invites you to /runtbord/nyar-2027")
    cia.write(".join input[name=name]", "Cia")
    cia.click(".front button.main")
    waitForPlace(cia, "/runtbord/nyar-2027")
    val bo = join(browser.newClient(390, 844, isPhone = true), bosLink, "Bo") // already a Snallian
    bo.go(link)
    bo.click(".box button.main")
    waitForPlace(bo, "/runtbord/nyar-2027")
    say(bo, "Gott nytt år!")
    for tab <- Seq(alma, cia) do waitForTexts(tab, "Gott nytt år!")
    alma.waitForText("2 av 40 har gått med")
    alma.savePicture("group-wide")
    alma.click(".group .close-link")
    alma.waitFor("!!document.querySelector('.group input')")
    browser.newClient(390, 844).open(link).waitForText("This link cannot be used")
    waitForTexts(cia, "Gott nytt år!")

  browserTest("mailAddress, wayBack: someone who has lost the only client gets back in with a link by mail"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val old = join(browser.newClient(390, 844, isPhone = true), link)
    old.click(".open-settings")
    old.write(".mail input", "alma@example.org")
    old.savePicture("mail-address")
    old.click(".mail button[type=submit]")
    old.waitForText("We have sent a code to alma@example.org")
    val code = server.mails.collectFirst { case Mail.Code("alma@example.org", _, _, code) => code }.get
    old.write(".mail input", if code == "000000" then "000001" else "000000")
    old.click(".mail button[type=submit]")
    old.waitForText("The code is wrong")
    old.savePicture("mail-code")
    old.eval("document.querySelector('.mail input').select()")
    old.command("Input.insertText")("text" -> code)
    old.click(".mail button[type=submit]")
    old.waitForText("Remove the address")
    old.savePicture("mail-known")
    old.press("Escape", 27)
    say(old, "remember this")
    waitForTexts(old, "remember this")

    val lost = browser.newClient(390, 844, isPhone = true, languages = "sv-SE")
    val tab = lost.open(server.config.url)
    tab.waitForText("Har du använt snallo förut?")
    tab.savePicture("way-back")
    tab.write(".way-back input", "alma@example.org")
    tab.click(".way-back button")
    tab.waitForText("är en länk på väg dit")
    tab.savePicture("way-back-asked")
    TestBrowser.waitUntil("the mail with the link")(server.mails.exists { case _: Mail.Links => true; case _ => false })
    val (_, text) = server.mails.last.write(server.config.inviteLink)
    val back = lost.open("http://localhost:\\d+/#invite=\\S+".r.findFirstIn(text).get)
    back.waitForText("Välkommen tillbaka, Alma")
    back.click(".front button.main")
    back.waitForText("Ansluten")
    waitForTexts(back, "remember this")
    old.waitForText("You now use snallo in one more client.")
    old.savePicture("new-client")

  browserTest("pasteLink: a link that opened inside another app is copied there, and used in the right web browser"): f =>
    import f.*
    val links = Seq("Alma", "Alma").map(server.adminLink)
    server.start()
    val app = browser.newClient(390, 844, isPhone = true, languages = "sv-SE").open(links(0))
    app.waitForText("Öppnades länken inuti en annan app")
    app.savePicture("link-in-app")
    app.eval("navigator.clipboard.writeText = text => { window.copied = text; return Promise.resolve() }")
    app.click(".wrong-place .copy")
    app.waitForText("Kopierad")
    val copied = app.eval("window.copied").str
    assertEquals(copied, links(0))
    app.reload()
    app.waitForText("Öppnades länken inuti en annan app")
    app.eval("navigator.clipboard.writeText = text => Promise.reject(new Error('not allowed'))")
    app.click(".wrong-place .copy")
    app.waitFor(s"document.querySelector('.wrong-place input')?.value == '$copied'") // to copy by hand

    val phone = browser.newClient(390, 844, isPhone = true, languages = "sv-SE").open(server.config.url)
    phone.waitForText("Har du en länk?")
    phone.write(".paste-link input", "http://localhost/")
    phone.waitForText("Det här ser inte ut som en länk till snallo.")
    phone.savePicture("paste-not-a-link")
    assert(phone.isTrue("document.querySelector('.paste-link button').disabled"))
    phone.write(".paste-link input", s" Hej! $copied Välkommen")
    phone.savePicture("paste-link")
    phone.click(".paste-link button")
    phone.write(".join input[name=name]", "Alma")
    phone.click(".front button.main")
    phone.waitForText("Ansluten")

    app.reload() // now it has been used
    app.waitForText("Länken går inte att använda")
    app.savePicture("link-refused")
    for link <- Seq(links(0), links(1)) do // also the same one again
      app.write(".paste-link input", link)
      app.eval("window.isBefore = true")
      app.click(".paste-link button")
      app.waitFor("!window.isBefore && !!document.querySelector('.front h1')")
      app.waitForText(if link == links(0) then "Länken går inte att använda" else "Välkommen till snallo")

  browserTest("openByPath, othersCannotSee, askForHelp: the path is an address, and shows only what one may see"): f =>
    import f.*
    val links = Seq("Alma", "Bo").map(server.adminLink)
    server.start()
    def at(path: String) = s"http://localhost:${server.port}$path"
    val alma = join(browser.newClient(1280, 800), links(0))
    val bo = join(browser.newClient(390, 844, isPhone = true), links(1), "Bo")
    create(alma, "family")
    waitForPlace(alma, "/snallian/alma/family")
    goTo(alma, "/snallo/help")
    alma.eval("history.back()")
    waitForPlace(alma, "/snallian/alma/family")
    alma.eval("history.forward()")
    waitForPlace(alma, "/snallo/help")
    say(alma, "Hur gör man?")
    goTo(bo, "/snallo/help")
    waitForTexts(bo, "Hur gör man?")
    bo.waitForText("Alma") // they have not met before
    bo.go(at("/snallo"))
    waitForPlace(bo, "/snallo/help")
    for path <- Seq("/snallian/alma/family", "/snallian/alma/other", "/open/alma") do
      bo.go(at(path))
      bo.waitForText("There is nothing here that you can see")
    bo.savePicture("nothing-narrow")
    bo.click(".nothing button")
    waitForPlace(bo, "/snallian/bo/me")
    bo.click(".place")
    bo.waitForText("Where do you want to go?")
    assert(!bo.pageText.contains("alma"))
    bo.savePicture("places-narrow")

  browserTest("clientKey: opening someone else's link, one's own old link or two tabs does no harm"): f =>
    import f.*
    val (almasLink, bosLink) = (server.adminLink("Alma"), server.adminLink("Bo"))
    server.start()
    val computer = browser.newClient(1280, 800)
    val (alma, secondTab) = (computer.open(almasLink), computer.open(almasLink))
    secondTab.waitForText("Welcome to snallo")
    for tab <- Seq(alma, secondTab) do tab.write(".join input[name=name]", "Alma")
    alma.click(".front button.main")
    alma.waitForText("Connected")
    secondTab.click(".front button.main") // the key of the first tab must not be replaced
    secondTab.waitForText("Connected")
    say(secondTab, "from the second tab")
    waitForTexts(alma, "from the second tab")

    alma.go(bosLink)
    alma.waitForText("the link was not used")
    alma.click(".box button")
    alma.waitFor("!document.querySelector('.box')")
    alma.go(almasLink)
    alma.waitForText("Connected")
    assert(!alma.pageText.contains("the link was not used"))
    join(browser.newClient(390, 844), bosLink, "Bo")

    val stranger = browser.newClient(390, 844).open(s"http://localhost:${server.port}/")
    stranger.waitForText("You need an invitation")

  browserTest("clientKey: a web browser that has used the first version of snallo can join again"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = browser.newClient(390, 844).open(s"http://localhost:${server.port}/style.css") // the same place, but not snallo
    alma.eval("""new Promise((done, failed) => {
      const opened = indexedDB.open('snallo', 1)
      opened.onupgradeneeded = () => opened.result.createObjectStore('device').put({ code: 'old', device: 'd1' }, 'this')
      opened.onsuccess = () => { opened.result.close(); done() }
      opened.onerror = failed
    })""")
    alma.go(link)
    alma.write(".join input[name=name]", "Alma")
    alma.click(".front button.main")
    alma.waitForText("Connected")

  browserTest("addOwnClient: a Snallian adds a phone, and snalls are shown on both"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val computer = join(browser.newClient(1280, 800), link)
    computer.click(".you button")
    val phone = joinAgain(browser.newClient(390, 844, isPhone = true), takeLink(computer))
    say(phone, "från telefonen")
    waitForTexts(computer, "från telefonen")
    assert(computer.isTrue("!!document.querySelector('.snall.own')"))

  browserTest("sendAndReceive: Enter sends and Shift+Enter makes a new line, and on a touch screen Enter is a new line"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(1280, 800), link)
    alma.write("textarea", "en")
    alma.press("Enter", 13, modifiers = 8)
    alma.command("Input.insertText")("text" -> "två")
    alma.press("Enter", 13)
    waitForTexts(alma, "en\ntvå")
    assertEquals(alma.eval("document.querySelector('textarea').value").str, "")

    alma.click(".you button")
    val phone = joinAgain(browser.newClient(390, 844, isPhone = true), takeLink(alma))
    phone.write("textarea", "ett")
    phone.press("Enter", 13)
    phone.command("Input.insertText")("text" -> "två")
    assertEquals(phone.eval("document.querySelector('textarea').value").str, "ett\ntvå")
    assertEquals(texts(phone), Seq("en\ntvå"))

  browserTest("sendAgainOnce: what is written without a connection is still there when the page is loaded again"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(390, 844, isPhone = true), link)
    server.stop()
    alma.waitForText("Not connected")
    say(alma, "ett")
    say(alma, "två")
    alma.write("textarea", "ett utkast")
    alma.waitFor("document.querySelectorAll('.snall.waiting').length == 2")
    server.start()
    alma.reload()
    waitForTexts(alma, "ett", "två")
    assertEquals(alma.eval("document.querySelector('textarea').value").str, "ett utkast")
    assertEquals(alma.eval("Object.keys(localStorage).filter(k => k.includes('unsent')).length").num, 0.0)

  browserTest("familyChannel: a text that is too long is not cut off, and cannot be sent"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val alma = join(browser.newClient(390, 844), link)
    alma.write("textarea", "x" * 4010)
    alma.waitForText("10 characters too long")
    assert(alma.isTrue("document.querySelector('.write button[type=submit]').disabled"))
    alma.savePicture("too-long")
