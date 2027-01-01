package snallo.server

import java.net.URI
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.nio.file.{Files, InvalidPathException, Path}

/** The settings of the server. The default values suit a developer.
  *
  * @param url     where Snallians find the web client, for example https://app.snallo.org
  * @param host    the network address to listen on
  * @param dataDir the directory where everything is stored
  * @param isBehindProxy true if everyone comes through a proxy, which tells where they come from in X-Forwarded-For. Then
  *                      nobody else may be able to reach the port, since they could say that they are anyone.
  * @param mail    how to send mail. Without a mail server snallo works, but cannot send any.
  * @param purgeAfterDays how long what a snall said before it was edited or deleted is kept
  */
case class Config(
  url: String = "http://localhost:8080",
  host: String = "127.0.0.1",
  port: Int = 8080,
  dataDir: Path = Path.of("data"),
  isBehindProxy: Boolean = false,
  mail: MailSettings = MailSettings(),
  purgeAfterDays: Int = snallo.Protocol.PurgeAfterDays,
):

  /** Web pages from other places than this may not connect. Written as web browsers do: in small letters, and without the
    * port if it is the usual one.
    */
  def origin: String =
    val u = URI.create(url)
    val scheme = u.getScheme.toLowerCase
    val isUsualPort = u.getPort == -1 || u.getPort == (if scheme == "https" then 443 else 80)
    s"$scheme://${u.getHost.toLowerCase}${if isUsualPort then "" else s":${u.getPort}"}"

  /** What is after # is not sent to the server when the page is loaded, so the code does not end up in log files. */
  def inviteLink(code: snallo.InviteCode): String = s"$origin/#invite=${code.value}"

/** @param address      the account at the mail server, which is also the sender
  * @param passwordFile only contains the password, so that the other settings can be shown to anyone
  */
case class MailSettings(host: String = "", port: Int = 465, address: String = "", passwordFile: Option[Path] = None):
  def isOn: Boolean = host.nonEmpty

object Config:
  val DefaultFile: Path = Path.of("snallo.conf")

  /** From the given file, or from snallo.conf if there is one, and otherwise the default values. Left says what is wrong. */
  def load(file: Option[Path]): Either[String, Config] = file match
    case None if !Files.exists(DefaultFile) => Right(Config())
    case _ =>
      val path = file.getOrElse(DefaultFile)
      for
        _      <- Either.cond(Files.isRegularFile(path), (), s"There is no file $path")
        text   <- read(path)
        config <- parse(text).left.map(problem => s"$path: $problem")
      yield config

  /** One setting per line, written as group.name=value. Empty lines and lines that start with # are skipped. */
  def parse(text: String): Either[String, Config] =
    val lines = text.linesIterator.map(_.trim).zipWithIndex.toVector
      .collect { case (line, i) if line.nonEmpty && !line.startsWith("#") => (line, i + 1) }
    lines.foldLeft[Either[String, (Config, Set[String])]](Right((Config(), Set.empty))): (result, next) =>
      val (line, nr) = next
      result.flatMap: (config, seen) =>
        val changed = line.split("=", 2).map(_.trim) match
          case Array(name, _) if seen(name) => Left(s"$name is set more than once")
          case Array(name, value)           => set(config, name, value).map(c => (c, seen + name))
          case _                            => Left(s"expected group.name=value, but found: $line")
        changed.left.map(problem => s"line $nr: $problem")
    .map((config, _) => config)
    .filterOrElse(c => !c.mail.isOn || c.mail.address.nonEmpty && c.mail.passwordFile.isDefined,
      "mail.host also needs mail.address and mail.passwordFile")

  private def set(config: Config, name: String, value: String): Either[String, Config] = name match
    case "server.url" =>
      Either.cond(isWebAddress(value), config.copy(url = value),
        s"$name is not a web address such as https://app.example.org: $value")
    case "server.host" =>
      Either.cond(value.nonEmpty, config.copy(host = value), s"$name is empty")
    case "server.port" =>
      port(name, value).map(p => config.copy(port = p))
    case "server.dataDir" =>
      path(value).map(p => config.copy(dataDir = p)).toRight(s"$name is not a directory name: $value")
    case "server.isBehindProxy" =>
      value.toBooleanOption.map(b => config.copy(isBehindProxy = b)).toRight(s"$name is not true or false: $value")
    case "mail.host" => Right(config.copy(mail = config.mail.copy(host = value)))
    case "mail.port" => port(name, value).map(p => config.copy(mail = config.mail.copy(port = p)))
    case "mail.address" =>
      Either.cond(value.isEmpty || snallo.Validate.isMailAddress(value), config.copy(mail = config.mail.copy(address = value)),
        s"$name is not a mail address: $value")
    case "mail.passwordFile" =>
      if value.isEmpty then Right(config.copy(mail = config.mail.copy(passwordFile = None)))
      else path(value).map(p => config.copy(mail = config.mail.copy(passwordFile = Some(p)))).toRight(s"$name is not a file name: $value")
    case "purge.afterDays" => number(name, value, max = MaxPurgeDays).map(n => config.copy(purgeAfterDays = n))
    case _ => Left(s"unknown setting: $name")

  /** Ten years. */
  private val MaxPurgeDays = 3650

  private def port(name: String, value: String): Either[String, Int] = number(name, value, max = 65535)

  private def number(name: String, value: String, max: Int): Either[String, Int] =
    value.toIntOption.filter(n => n >= 0 && n <= max).toRight(s"$name is not a number from 0 to $max: $value")

  private def read(path: Path): Either[String, String] =
    try Right(Files.readString(path, StandardCharsets.UTF_8))
    catch case _: CharacterCodingException => Left(s"$path is not written in UTF-8")

  /** Only scheme, host and port, since the web client is always at the top of its address. */
  private def isWebAddress(url: String): Boolean =
    try
      val u = URI.create(url)
      u.getScheme != null && Set("http", "https").contains(u.getScheme.toLowerCase) && u.getHost != null && u.getRawUserInfo == null
        && Set("", "/").contains(u.getRawPath) && u.getRawQuery == null && u.getRawFragment == null
    catch case _: IllegalArgumentException => false

  private def path(name: String): Option[Path] =
    try Option.when(name.nonEmpty)(Path.of(name))
    catch case _: InvalidPathException => None
