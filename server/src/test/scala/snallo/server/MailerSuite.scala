package snallo.server

import snallo.{InviteCode, UserId}
import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import java.security.KeyStore
import java.util.Base64
import javax.net.ssl.{KeyManagerFactory, SSLContext, SSLServerSocket, SSLSocketFactory, TrustManagerFactory}
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.DurationInt

/** Against a small mail server of our own, so no mail is sent to anyone. */
class MailerSuite extends munit.FunSuite:
  private given ExecutionContext = ExecutionContext.global
  private var dir: Path = null
  private var context: SSLContext = null

  override def beforeAll(): Unit =
    dir = Files.createTempDirectory("snallo-mail")
    val store = dir.resolve("keys.p12")
    val keytool = Path.of(System.getProperty("java.home"), "bin", "keytool").toString
    val made = ProcessBuilder(keytool, "-genkeypair", "-alias", "mail", "-keyalg", "EC", "-dname", "CN=localhost",
      "-ext", "san=dns:localhost", "-storetype", "PKCS12", "-keystore", store.toString, "-storepass", "secret")
      .redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start().waitFor()
    assertEquals(made, 0)
    val keys = KeyStore.getInstance(store.toFile, "secret".toCharArray)
    val keyManagers = KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm)
    keyManagers.init(keys, "secret".toCharArray)
    // A certificate that is trusted has to be stored without its private key.
    val trusted = KeyStore.getInstance("PKCS12")
    trusted.load(null, null)
    trusted.setCertificateEntry("mail", keys.getCertificate("mail"))
    val trustManagers = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
    trustManagers.init(trusted)
    context = SSLContext.getInstance("TLS")
    context.init(keyManagers.getKeyManagers, trustManagers.getTrustManagers, null)

  override def afterAll(): Unit = TestServer.deleteAll(dir)

  /** @param refuse the start of a line that the mail server says no to
    * @return what the client got, and all lines that the mail server received
    */
  private def exchange(to: String = "alma@example.org", subject: String = "Hi", text: String = "Hello", refuse: String = "nothing",
    host: String = "localhost", sockets: SSLSocketFactory = context.getSocketFactory): (Either[String, Unit], Vector[String]) =
    val listening = context.getServerSocketFactory.createServerSocket(0).asInstanceOf[SSLServerSocket]
    val received = Future:
      try
        val socket = listening.accept()
        socket.setSoTimeout(5000)
        val in = BufferedReader(InputStreamReader(socket.getInputStream, UTF_8))
        def answer(text: String) = { socket.getOutputStream.write(s"$text\r\n".getBytes(UTF_8)); socket.getOutputStream.flush() }
        var lines = Vector.empty[String]
        var isText = false
        answer("220 ready")
        try
          for line <- Iterator.continually(in.readLine()).takeWhile(l => l != null && l != "QUIT") do
            lines :+= line
            if line.startsWith(refuse) then answer("550 no")
            else if isText then { if line == "." then { isText = false; answer("250 saved") } }
            else if line.startsWith("EHLO") then answer("250-hello\r\n250-SIZE 1000\r\n250 AUTH PLAIN")
            else if line.startsWith("AUTH") then answer("235 welcome")
            else if line == "DATA" then { isText = true; answer("354 go on") }
            else answer("250 ok")
        finally socket.close()
        lines
      catch case _: java.io.IOException => Vector.empty // the client did not trust us, or never came
    try
      val mailer = Mailer(MailSettings(host, listening.getLocalPort, "snallo@example.org", Some(dir)), "pass word", sockets, 5000)
      val result = mailer.send(to, subject, text)
      listening.close()
      (result, Await.result(received, 10.seconds))
    finally listening.close()

  test("a mail is sent with all letters intact"):
    val text = "Hej!\n.\nå ä ö 😀\n" + "a long line " * 100
    val (result, lines) = exchange(subject = "Välkommen till snallo, här är din kod", text = text)
    assertEquals(result, Right(()))
    val signIn = lines.find(_.startsWith("AUTH PLAIN ")).get.drop(11)
    assertEquals(String(Base64.getDecoder.decode(signIn), UTF_8), "\u0000snallo@example.org\u0000pass word")
    assert(lines.contains("MAIL FROM:<snallo@example.org>"))
    assert(lines.contains("RCPT TO:<alma@example.org>"))
    val (head, body) = lines.drop(lines.indexOf("DATA") + 1).span(_.nonEmpty)
    assert(head.contains("From: snallo <snallo@example.org>"))
    assert(head.contains("To: <alma@example.org>"))
    assert(lines.forall(l => l.length <= 78 && l.forall(c => c < 128)), "too long, or not ASCII")
    assertEquals(String(Base64.getMimeDecoder.decode(body.init.mkString("\r\n")), UTF_8), text)
    val subject = head.dropWhile(!_.startsWith("Subject: ")).mkString.drop(9)
    val words = "=\\?UTF-8\\?B\\?([^?]*)\\?=".r.findAllMatchIn(subject).map(m => String(Base64.getDecoder.decode(m.group(1)), UTF_8))
    assertEquals(words.mkString, "Välkommen till snallo, här är din kod")

  test("what the mail server refuses is told, and nothing more is sent"):
    val (wrongPassword, lines) = exchange(refuse = "AUTH")
    assertEquals(wrongPassword, Left("The mail server said no (signing in): 550 no"))
    assert(!lines.exists(_.startsWith("MAIL")))
    assertEquals(exchange(refuse = "RCPT")._1, Left("The mail server said no (receiver): 550 no"))

  test("an address cannot be used to give the mail server orders"):
    for bad <- Seq("", "alma", "alma@localhost", "a@b.se>\r\nRCPT TO:<c@d.se", "a@b.se\nBcc: c@d.se", "a b@c.se", "a@b.se,c@d.se", "<a@b.se>", "å@b.se") do
      assert(!snallo.Validate.isMailAddress(bad), bad)
      assert(Mailer(MailSettings("localhost", 1, "snallo@example.org"), "x").send(bad, "", "").left.exists(_.startsWith("This is not")), bad)
    for good <- Seq("alma@example.org", "alma.b+snallo@mail.example.co.uk", "a_b-c@x-y.se") do assert(snallo.Validate.isMailAddress(good), good)

  test("the password is not sent to a mail server that cannot show who it is"):
    val notTrusted = SSLSocketFactory.getDefault.asInstanceOf[SSLSocketFactory]
    val (unknown, first) = exchange(sockets = notTrusted)
    assert(unknown.left.exists(_.startsWith("No contact with the mail server")), unknown)
    val (otherName, second) = exchange(host = "127.0.0.1") // the certificate is for localhost
    assert(otherName.left.exists(_.startsWith("No contact with the mail server")), otherName)
    assertEquals(first ++ second, Vector.empty)

  test("the file with the password has to be hidden from others"):
    val file = dir.resolve("password")
    def open = Mailer.open(MailSettings("localhost", 465, "snallo@example.org", Some(file))).map(_ => "opened")
    assert(open.left.exists(_.startsWith("There is no file")))
    Files.writeString(file, "secret\n")
    Files.setPosixFilePermissions(file, PosixFilePermissions.fromString("rw-r--r--"))
    assert(open.left.exists(_.startsWith("Others can read")))
    Files.setPosixFilePermissions(file, PosixFilePermissions.fromString("rw-------"))
    assertEquals(open, Right("opened"))
    Files.writeString(file, "\n")
    assert(open.left.exists(_.contains("one line with the password")))
    assert(Mailer.open(MailSettings()).left.exists(_.startsWith("No mail server is set")))

  test("what snallo writes has the code or the links, in the language of the reader"):
    val links = Seq(UserId("alma") -> InviteCode("k1"), UserId("bo") -> InviteCode("k2"))
    for (language, word) <- Seq("sv" -> "Hej!", "en" -> "Hi!", "de" -> "Hi!") do
      val (_, code) = Mail.Code("alma@example.org", language, UserId("alma"), "123456").write(_.value)
      assert(code.startsWith(word) && code.contains("\n123456\n") && code.contains("alma"), code)
      val (_, back) = Mail.Links("alma@example.org", language, links).write(code => s"https://example.org/#invite=${code.value}")
      assert(back.startsWith(word) && back.contains("alma: https://example.org/#invite=k1\nbo: https://example.org/#invite=k2\n"), back)

  test("a mail that cannot be sent does not stop the next one, and its address is not in the log"):
    val problems = java.util.concurrent.LinkedBlockingQueue[String]()
    val queue = MailQueue(Mailer(MailSettings("localhost", 1, "snallo@example.org", Some(dir)), "secret", context.getSocketFactory, 1000),
      Config(), onProblem = problems.put(_))
    queue.start()
    for address <- Seq("not an address", "alma@example.org") do queue.put(Mail.Code(address, "en", UserId("alma"), "123456"))
    val told = Seq.fill(2)(problems.poll(10, java.util.concurrent.TimeUnit.SECONDS))
    assertEquals(told.head, "This is not a mail address: (address)")
    assert(told(1).startsWith("No contact with the mail server") && !told(1).contains("alma"), told(1))
