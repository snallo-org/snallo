package snallo.server

import java.nio.file.{Files, Path}

class ConfigSuite extends munit.FunSuite:

  test("safeConfiguration: without settings, the default values are used"):
    assertEquals(Config.parse(""), Right(Config()))
    assertEquals(Config.parse("\n  \n# server.port=1\n"), Right(Config()))

  test("safeConfiguration: the example file has all settings, with their default values"):
    val example = Files.readString(Seq("snallo.conf.example", "../snallo.conf.example").map(Path.of(_)).find(Files.exists(_)).get)
    assertEquals(Config.parse(example), Right(Config()))
    val names = example.linesIterator.filter(_.matches("(server|mail|purge)\\..*")).map(_.takeWhile(_ != '=')).toSet
    assertEquals(names, Set("purge.afterDays", "server.url", "server.host", "server.port", "server.dataDir", "server.isBehindProxy",
      "mail.host", "mail.port", "mail.address", "mail.passwordFile"))

  test("configureServer: all settings can be changed"):
    val text = "server.url = https://app.example.org\r\nserver.host=0.0.0.0\r\nserver.port=9000\r\nserver.dataDir=/srv/a=b\nserver.isBehindProxy=true"
    assertEquals(Config.parse(text), Right(Config("https://app.example.org", "0.0.0.0", 9000, Path.of("/srv/a=b"), isBehindProxy = true)))

  test("configurePurge: the number of days can be changed, and is 30 if nothing is said"):
    assertEquals(Config().purgeAfterDays, 30)
    for days <- Seq(0, 7, 3650) do assertEquals(Config.parse(s"purge.afterDays=$days"), Right(Config(purgeAfterDays = days)))
    for bad <- Seq("-1", "3651", "a month", "") do
      assertEquals(Config.parse(s"purge.afterDays=$bad"), Left(s"line 1: purge.afterDays is not a number from 0 to 3650: $bad"))

  test("configureServer: mail needs a server, an account and a file with the password"):
    val text = "mail.host=smtp.example.org\nmail.port=4650\nmail.address=snallo@example.org\nmail.passwordFile=/etc/secret"
    assertEquals(Config.parse(text).map(_.mail),
      Right(MailSettings("smtp.example.org", 4650, "snallo@example.org", Some(Path.of("/etc/secret")))))
    assertEquals(Config.parse("mail.host=smtp.example.org"), Left("mail.host also needs mail.address and mail.passwordFile"))
    assertEquals(Config.parse("mail.address=snallo"), Left("line 1: mail.address is not a mail address: snallo"))

  test("wrongSetting: the message says which setting is wrong, and where"):
    for (text, expected) <- Seq(
      "server.prot=80"                   -> "line 1: unknown setting: server.prot",
      "# hi\nserver.port=many"           -> "line 2: server.port is not a number from 0 to 65535: many",
      "server.port=65536"                -> "line 1: server.port is not a number from 0 to 65535: 65536",
      "server.port="                     -> "line 1: server.port is not a number from 0 to 65535: ",
      "server.isBehindProxy=yes"         -> "line 1: server.isBehindProxy is not true or false: yes",
      "server.host="                     -> "line 1: server.host is empty",
      "server.dataDir="                  -> "line 1: server.dataDir is not a directory name: ",
      "server.port=1\nserver.port=1"     -> "line 2: server.port is set more than once",
      "server.port"                      -> "line 1: expected group.name=value, but found: server.port",
    ) do assertEquals(Config.parse(text), Left(expected))
    for bad <- Seq("app.example.org", "ftp://example.org", "https://", "https://example.org/chat", "https://a b", "") do
      assert(Config.parse(s"server.url=$bad").left.exists(_.contains("server.url")), bad)

  test("wrongSetting: a file that is named but missing, or not in UTF-8, stops the start"):
    val dir = Files.createTempDirectory("snallo-conf")
    val file = dir.resolve("my.conf")
    assert(Config.load(Some(file)).left.exists(_.contains("There is no file")))
    Files.write(file, "# p\u00e5".getBytes("ISO-8859-1"))
    assert(Config.load(Some(file)).left.exists(_.contains("not written in UTF-8")))
    Files.writeString(file, "server.port=1")
    assertEquals(Config.load(Some(file)), Right(Config(port = 1)))
    Files.delete(file)
    Files.delete(dir)

  test("configureServer: the address is compared with what web browsers send, which is without capitals and usual ports"):
    for (url, origin) <- Seq(
      "https://App.Example.org/"     -> "https://app.example.org",
      "https://app.example.org:443"  -> "https://app.example.org",
      "http://localhost:80"          -> "http://localhost",
      "http://localhost:8080"        -> "http://localhost:8080",
      "https://localhost:80"         -> "https://localhost:80",
      "HTTP://[::1]:8080"            -> "http://[::1]:8080",
    ) do assertEquals(Config.parse(s"server.url=$url").map(_.origin), Right(origin))
