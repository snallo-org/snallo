package snallo.server

class WebClientSuite extends BrowserSuite:

  browserTest("sendAndReceive, comeBackLater, linkWorksOnce: a family chats, and the server is restarted"): f =>
    import f.*
    val almasLink = server.adminLink("Alma")
    server.start()
    val (computer, phone) = (browser.newClient(1280, 800), browser.newClient(390, 844, isPhone = true))
    val almaFront = computer.open(almasLink)
    almaFront.waitForText("Welcome to snallo")
    almaFront.savePicture("join-wide")
    almaFront.click(".front button.main")
    almaFront.waitForText("No snalls yet")
    val alma = almaFront
    assertEquals(alma.eval("location.href").str, s"http://localhost:${server.port}/", "the code is still in the address")
    val bosLink = invite(alma, "Bo")

    val bo = phone.open(bosLink)
    bo.waitForText("Welcome to snallo")
    bo.savePicture("join-narrow")
    bo.click(".front button.main")
    bo.waitForText("Connected")
    alma.waitFor("[...document.querySelectorAll('.members li')].some(e => e.textContent.includes('Bo'))")

    say(alma, "Hej Bo! 😀")
    waitForTexts(bo, "Hej Bo! 😀")
    val nasty = "<img src=x onerror=alert(1)>\n<b>två rader</b>"
    say(bo, nasty)
    waitForTexts(alma, "Hej Bo! 😀", nasty)

    server.stop()
    alma.waitForText("Not connected")
    say(alma, "skrivet utan nät")
    alma.waitForText("Will be sent when you are connected")
    alma.savePicture("offline-wide")
    server.start()
    waitForTexts(bo, "Hej Bo! 😀", nasty, "skrivet utan nät")
    waitForTexts(alma, "Hej Bo! 😀", nasty, "skrivet utan nät")

    bo.reload() // the client is remembered, and the history is still there
    waitForTexts(bo, "Hej Bo! 😀", nasty, "skrivet utan nät")
    val eve = browser.newClient(390, 844, isPhone = true).open(bosLink)
    eve.click(".front button.main")
    eve.waitForText("This link cannot be used")
    bo.savePicture("chat-narrow")
    alma.savePicture("chat-wide")

  browserTest("clientKey: opening someone else's link, one's own old link or two tabs does no harm"): f =>
    import f.*
    val almasLink = server.adminLink("Alma")
    server.start()
    val computer = browser.newClient(1280, 800)
    val (alma, secondTab) = (computer.open(almasLink), computer.open(almasLink))
    secondTab.waitForText("Welcome to snallo")
    alma.click(".front button.main")
    alma.waitForText("Connected")
    secondTab.click(".front button.main") // the key of the first tab must not be replaced
    secondTab.waitForText("Connected")
    say(secondTab, "from the second tab")
    waitForTexts(alma, "from the second tab")

    val bosLink = invite(alma, "Bo")
    alma.go(bosLink)
    alma.waitForText("the link was not used")
    alma.click(".box button")
    alma.waitFor("!document.querySelector('.box')")
    alma.go(almasLink)
    alma.waitForText("Connected")
    assert(!alma.pageText.contains("the link was not used"))
    join(browser.newClient(390, 844), bosLink)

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
    alma.click(".front button.main")
    alma.waitForText("Connected")

  browserTest("addOwnClient: a member adds a phone, and snalls are shown on both"): f =>
    import f.*
    val link = server.adminLink("Alma")
    server.start()
    val computer = join(browser.newClient(1280, 800), link)
    computer.click(".members li button")
    val phone = join(browser.newClient(390, 844, isPhone = true), takeLink(computer))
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

    alma.click(".members li button")
    val phone = join(browser.newClient(390, 844, isPhone = true), takeLink(alma))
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
