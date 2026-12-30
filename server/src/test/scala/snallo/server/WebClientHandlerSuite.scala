package snallo.server

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.net.http.HttpResponse.BodyHandlers

class WebClientHandlerSuite extends munit.FunSuite:

  private val http = HttpClient.newHttpClient()

  private val server = FunFixture[TestServer](_ => TestServer(), _.delete())

  private def ask(server: TestServer, path: String, method: String = "GET", headers: Seq[String] = Seq.empty): HttpResponse[String] =
    val request = HttpRequest.newBuilder(URI.create(s"http://localhost:${server.port}$path"))
      .method(method, HttpRequest.BodyPublishers.noBody())
    headers.grouped(2).foreach { case Seq(name, value) => request.header(name, value) }
    http.send(request.build(), BodyHandlers.ofString())

  private def header(response: HttpResponse[?], name: String): String = response.headers.firstValue(name).orElse("")

  server.test("webClient: the server hands out the page and what it needs, with a policy against foreign scripts"): server =>
    server.start()
    for (path, kind) <- Seq("/" -> "text/html", "/snallian/alma/me" -> "text/html", "/snallo" -> "text/html", "/friends/all" -> "text/html", "/friends/20261231-party" -> "text/html", "/main.js" -> "text/javascript", "/style.css" -> "text/css", "/icon.svg" -> "image/svg", "/touch-icon.png" -> "image/png") do
      val response = ask(server, path)
      assertEquals(response.statusCode, 200, path)
      assert(header(response, "Content-Type").startsWith(kind), path)
      assert(response.body.nonEmpty, path)
      val policy = header(response, "Content-Security-Policy")
      assert(policy.contains("default-src 'none'") && policy.contains(s"ws://localhost:${server.port}"), policy)

  server.test("webClient: a file that has not changed is not sent again, and a zipped one is smaller"): server =>
    server.start()
    val first = ask(server, "/main.js")
    val again = ask(server, "/main.js", headers = Seq("If-None-Match", header(first, "ETag")))
    assertEquals((again.statusCode, again.body), (304, ""))
    val zipped = ask(server, "/main.js", headers = Seq("Accept-Encoding", "gzip, br"))
    assertEquals(header(zipped, "Content-Encoding"), "gzip")
    assert(header(zipped, "Content-Length").toInt < header(first, "Content-Length").toInt / 2)
    assertEquals(ask(server, "/", method = "HEAD").body, "")

  server.test("webClient: nothing else can be fetched, and an ordinary request for the WebSocket does no harm"): server =>
    server.start()
    for path <- Seq("/registry.jsonl", "/../snallo.conf", "/%2e%2e/snallo.conf", "/web/index.html", "/main.js/", "//", "/snallian/", "/snallian/Alma", "/snallian/../main.js/x", "/ws") do
      val status = ask(server, path).statusCode
      assert(Set(400, 404).contains(status), s"$path: $status")
    assertEquals(ask(server, "/", method = "POST").statusCode, 404)
