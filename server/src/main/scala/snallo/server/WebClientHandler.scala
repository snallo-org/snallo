package snallo.server

import snallo.{Path, Tree}
import org.eclipse.jetty.http.{HttpHeader, HttpMethod, HttpStatus}
import org.eclipse.jetty.server.{Handler, Request, Response}
import org.eclipse.jetty.util.Callback
import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.security.MessageDigest
import java.util.HexFormat
import java.util.zip.GZIPOutputStream

/** Hands out the web client. It consists of a few files that are in the program itself and are kept in memory, so no
  * request can reach any other file.
  */
class WebClientHandler(origin: String) extends Handler.Abstract.NonBlocking:
  import WebClientHandler.*

  private val pages: Map[String, Page] =
    Map(
      "/"          -> Page.load("index.html", "text/html; charset=utf-8"),
      "/main.js"   -> Page.load("main.js", "text/javascript; charset=utf-8"),
      "/style.css" -> Page.load("style.css", "text/css; charset=utf-8"),
      "/icon.svg"  -> Page.load("icon.svg", "image/svg+xml"),
      "/touch-icon.png" -> Page.load("touch-icon.png", "image/png"), // for the home screen of a phone
    )

  /** The browser refuses everything that does not come from snallo itself, such as scripts that someone has managed to
    * put on the page. The address of the WebSocket is written out, since older versions of Safari need it.
    */
  private val contentPolicy = Seq(
    "default-src 'none'",
    "script-src 'self'",
    "style-src 'self'",
    "img-src 'self'",
    s"connect-src 'self' ${origin.replaceFirst("^http", "ws")}",
    "base-uri 'none'",
    "form-action 'none'",
    "frame-ancestors 'none'",
  ).mkString("; ")

  /** The page is the same for all places in the tree. It is not known here who asks, so nothing tells if there is a leaf. */
  private def pageAt(address: String): Option[Page] =
    val isInTree = Path.read(address).exists(path => Tree.Branches.exists(branch => path == branch || path.isIn(branch)))
    pages.get(if isInTree then "/" else address)

  override def handle(request: Request, response: Response, callback: Callback): Boolean =
    val isRead = HttpMethod.GET.is(request.getMethod) || HttpMethod.HEAD.is(request.getMethod)
    pageAt(Request.getPathInContext(request)).filter(_ => isRead) match
      case None       => Response.writeError(request, response, callback, HttpStatus.NOT_FOUND_404)
      case Some(page) => answer(page, request, response, callback)
    true

  private def answer(page: Page, request: Request, response: Response, callback: Callback): Unit =
    def isInHeader(header: HttpHeader, text: String) = Option(request.getHeaders.get(header)).exists(_.contains(text))
    val headers = response.getHeaders
    headers.put(HttpHeader.CONTENT_TYPE, page.contentType)
    headers.put(HttpHeader.ETAG, page.tag)
    headers.put(HttpHeader.CACHE_CONTROL, "no-cache") // the browser asks each time if there is a newer version
    headers.put(HttpHeader.VARY, "Accept-Encoding")
    headers.put("Content-Security-Policy", contentPolicy)
    headers.put("X-Content-Type-Options", "nosniff")
    headers.put("Referrer-Policy", "no-referrer")
    if isInHeader(HttpHeader.IF_NONE_MATCH, page.tag) then
      response.setStatus(HttpStatus.NOT_MODIFIED_304)
      callback.succeeded()
    else
      val isZipped = isInHeader(HttpHeader.ACCEPT_ENCODING, "gzip")
      if isZipped then headers.put(HttpHeader.CONTENT_ENCODING, "gzip")
      val bytes = if isZipped then page.zipped else page.bytes
      headers.put(HttpHeader.CONTENT_LENGTH, bytes.length)
      response.write(true, ByteBuffer.wrap(bytes), callback) // Jetty leaves out the content if the method is HEAD

object WebClientHandler:
  private class Page(val bytes: Array[Byte], val contentType: String):
    val zipped: Array[Byte] =
      val out = ByteArrayOutputStream()
      val zip = GZIPOutputStream(out)
      zip.write(bytes)
      zip.close()
      out.toByteArray

    /** Different for each version of the content. */
    val tag: String = "W/\"" + HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(bytes).take(12)) + "\""

  private object Page:
    def load(name: String, contentType: String): Page =
      val in = Option(getClass.getResourceAsStream(s"/web/$name"))
        .getOrElse(throw IllegalStateException(s"the program was built without $name"))
      try Page(in.readAllBytes(), contentType) finally in.close()
