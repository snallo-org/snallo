package snallo.server

import java.io.{BufferedReader, IOException, InputStreamReader}
import java.net.InetSocketAddress
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermission
import java.time.ZonedDateTime
import java.time.format.DateTimeFormatter
import java.util.{Base64, UUID}
import javax.net.ssl.{SSLSocket, SSLSocketFactory}

/** Sends mail through the mail server of a mail provider, with the protocol SMTP and encrypted from the start (port 465).
  * It waits for the mail server, so never use it in the thread that owns the state.
  */
class Mailer(
  settings: MailSettings,
  password: String,
  sockets: SSLSocketFactory = SSLSocketFactory.getDefault.asInstanceOf[SSLSocketFactory],
  timeoutMillis: Int = 20_000,
):

  /** Right means that the mail server has taken over the mail, but it can still end up as spam or be refused later.
    * Left says what went wrong. It can contain the address, so do not write it to the log.
    */
  def send(to: String, subject: String, text: String): Either[String, Unit] =
    if !Mailer.isAddress(to) then Left(s"This is not a mail address: $to")
    else
      try
        val socket = connect()
        try converse(socket, to, message(to, subject, text)) finally socket.close()
      catch case e: IOException => Left(s"No contact with the mail server ${settings.host}: ${Problem.describe(e)}")

  private def connect(): SSLSocket =
    val socket = sockets.createSocket().asInstanceOf[SSLSocket]
    try
      // Otherwise anyone with a valid certificate for another name could pretend to be the mail server.
      val parameters = socket.getSSLParameters
      parameters.setEndpointIdentificationAlgorithm("HTTPS")
      socket.setSSLParameters(parameters)
      socket.setSoTimeout(timeoutMillis)
      socket.connect(InetSocketAddress(settings.host, settings.port), timeoutMillis)
      socket.startHandshake()
      socket
    catch case e: IOException => { socket.close(); throw e }

  private def converse(socket: SSLSocket, to: String, message: String): Either[String, Unit] =
    val in = BufferedReader(InputStreamReader(socket.getInputStream, StandardCharsets.UTF_8))
    val out = socket.getOutputStream

    def write(line: String): Unit =
      out.write(s"$line\r\n".getBytes(StandardCharsets.UTF_8))
      out.flush()

    /** An answer can have several lines. All but the last one have a hyphen after the number. */
    def expect(code: String, step: String): Either[String, Unit] =
      val line = Iterator.continually(in.readLine()).dropWhile(l => l != null && l.lift(3).contains('-')).next()
      if line == null then Left(s"The mail server hung up ($step)")
      else Either.cond(line.startsWith(code), (), s"The mail server said no ($step): $line")

    def say(line: String, code: String, step: String): Either[String, Unit] =
      write(line)
      expect(code, step)

    val signIn = Base64.getEncoder.encodeToString(s"\u0000${settings.address}\u0000$password".getBytes(StandardCharsets.UTF_8))
    for
      _ <- expect("220", "greeting")
      _ <- say(s"EHLO ${settings.address.dropWhile(_ != '@').drop(1)}", "250", "hello")
      _ <- say(s"AUTH PLAIN $signIn", "235", "signing in")
      _ <- say(s"MAIL FROM:<${settings.address}>", "250", "sender")
      _ <- say(s"RCPT TO:<$to>", "25", "receiver")
      _ <- say("DATA", "354", "before the text")
      _ <- say(s"$message\r\n.", "250", "after the text")
    yield
      // The mail has been sent, whatever happens now.
      try write("QUIT") catch case _: IOException => ()

  /** The text is in Base64, so it cannot contain a line that means something in SMTP. */
  private def message(to: String, subject: String, text: String): String =
    val body = Base64.getMimeEncoder.encodeToString(text.getBytes(StandardCharsets.UTF_8))
    Seq(
      s"From: snallo <${settings.address}>",
      s"To: <$to>",
      s"Subject: ${Mailer.encodeHeader(subject)}",
      s"Date: ${DateTimeFormatter.RFC_1123_DATE_TIME.format(ZonedDateTime.now())}",
      s"Message-ID: <${UUID.randomUUID()}${settings.address.dropWhile(_ != '@')}>",
      "Auto-Submitted: auto-generated", // so that nobody's vacation reply answers
      "MIME-Version: 1.0",
      "Content-Type: text/plain; charset=utf-8",
      "Content-Transfer-Encoding: base64",
      "",
      body,
    ).mkString("\r\n")

object Mailer:
  /** Left says what is wrong with the settings. */
  def open(settings: MailSettings): Either[String, Mailer] =
    for
      file     <- settings.passwordFile.filter(_ => settings.isOn).toRight("No mail server is set: see mail.host in snallo.conf.example")
      password <- readPassword(file)
    yield Mailer(settings, password)

  /** Stricter than the standard. Nothing that has a meaning in SMTP or in the head of a mail gets through. */
  def isAddress(text: String): Boolean =
    text.length <= 254 && text.matches("[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]{1,64}@[A-Za-z0-9-]+(\\.[A-Za-z0-9-]+)+")

  private def readPassword(file: Path): Either[String, String] =
    try
      if !Files.isRegularFile(file) then Left(s"There is no file $file")
      else if isOpenToOthers(file) then Left(s"Others can read the password in $file. Run: chmod 600 $file")
      else
        val password = Files.readString(file, StandardCharsets.UTF_8).stripLineEnd
        Either.cond(password.nonEmpty && !password.exists(_.isControl), password, s"$file should have one line with the password")
    catch
      case _: CharacterCodingException => Left(s"$file is not written in UTF-8")
      case e: IOException              => Left(s"Cannot read $file: ${Problem.describe(e)}")

  private def isOpenToOthers(file: Path): Boolean =
    import PosixFilePermission.*
    try Seq(GROUP_READ, GROUP_WRITE, OTHERS_READ, OTHERS_WRITE).exists(Files.getPosixFilePermissions(file).contains(_))
    catch case _: UnsupportedOperationException => false // Windows

  /** Anything but plain ASCII is written as encoded words (RFC 2047), which may be at most 75 characters each. */
  private[server] def encodeHeader(text: String): String =
    if text.forall(c => c >= ' ' && c <= '~') then text
    else
      text.codePoints.toArray.grouped(10)
        .map(part => Base64.getEncoder.encodeToString(String(part, 0, part.length).getBytes(StandardCharsets.UTF_8)))
        .map(encoded => s"=?UTF-8?B?$encoded?=").mkString("\r\n ")
