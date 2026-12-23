package snallo.server

import java.net.URI
import java.nio.file.Path

/** @param url where members find the web client, for example https://app.snallo.org */
case class Config(host: String, port: Int, dataDir: Path, url: String):

  /** Web pages from other places than this may not connect. */
  def origin: String =
    val u = URI.create(url)
    s"${u.getScheme}://${u.getRawAuthority}"

  /** What is after # is not sent to the server when the page is loaded, so the code does not end up in log files. */
  def inviteLink(code: snallo.InviteCode): String = s"$origin/#invite=${code.value}"

object Config:
  /** From environment variables, with values that suit a developer as default. Left says what is wrong. */
  def from(env: Map[String, String]): Either[String, Config] =
    val url = env.getOrElse("SNALLO_URL", "http://localhost:8080")
    val port = env.getOrElse("SNALLO_PORT", "8080")
    for
      p <- port.toIntOption.filter(p => p >= 0 && p <= 65535).toRight(s"SNALLO_PORT is not a port: $port")
      _ <- parse(url)
        .filter(u => Set("http", "https").contains(u.getScheme) && u.getRawAuthority != null)
        .toRight(s"SNALLO_URL is not a web address: $url")
    yield Config(env.getOrElse("SNALLO_HOST", "127.0.0.1"), p, Path.of(env.getOrElse("SNALLO_DATA", "data")), url)

  private def parse(url: String): Option[URI] =
    try Some(URI.create(url))
    catch case _: IllegalArgumentException => None
