package snallo.server

import snallo.*
import snallo.Json.given
import org.eclipse.jetty.http.{HttpHeader, HttpStatus}
import org.eclipse.jetty.server.{Request, Response, Server, ServerConnector}
import org.eclipse.jetty.util.thread.VirtualThreadPool
import org.eclipse.jetty.websocket.api.{Callback, Session, StatusCode}
import org.eclipse.jetty.websocket.server.WebSocketUpgradeHandler
import java.nio.ByteBuffer
import java.time.Duration
import scala.collection.mutable
import scala.util.control.NonFatal

/** Connects the core to the network and the disk.
  *
  * Everything that happens is put in a queue, and one single thread takes it from there. Only that thread touches the
  * state and the files, so nothing else has to be protected from other threads.
  *
  * @param onUnexpected called when something went wrong for one client, and the server goes on for the others
  * @param onFatal      called when the server cannot go on, for example when the disk is full
  * @param sendMail     must return at once. None if there is no mail server
  */
class SnalloServer(
  config: Config,
  initial: State,
  store: StateStore,
  env: Env,
  limits: SnalloServer.Limits,
  onUnexpected: Throwable => Unit,
  onFatal: Throwable => Unit,
  sendMail: Option[Mail => Unit] = None,
  build: String = Build.Id,
):
  import SnalloServer.*

  private enum Input:
    case Opened(id: ConnectionId, session: Session, place: Visitors.Place)
    case Received(id: ConnectionId, json: String)
    case Answered(id: ConnectionId) // a ping
    case Closed(id: ConnectionId)
    case MakeMailLinks(address: String, language: String)
    case Tick
    case Stop

  private class ConnectedClient(val session: Session, val place: Visitors.Place):
    val openedAt: Long = System.nanoTime()
    var heardAt: Long = openedAt

  private val inputs  = Concurrent.MutableFifoSeq[Input]()
  private val stopped = Concurrent.MutableLatch()
  private val nextNr  = java.util.concurrent.atomic.AtomicLong(1)

  private val visitors = Visitors(limits.connectionsPerPlace, limits.failuresPerPlace, limits.failurePeriod)

  private val jetty = Server(VirtualThreadPool())
  private val connector = ServerConnector(jetty)

  /** The port that is used, also when the port in the configuration is 0, which means any free port. */
  def port: Int = connector.getLocalPort

  def start(): Unit =
    connector.setHost(config.host)
    connector.setPort(config.port)
    jetty.addConnector(connector)
    jetty.setHandler(webSocketHandler())
    Concurrent.run("owner")(ownState())
    Concurrent.run("ticker"):
      while !stopped.isTrue do
        Thread.sleep(limits.tick)
        inputs.put(Input.Tick)
    jetty.start()

  /** Returns when everything that has been received is taken care of. */
  def stop(): Unit =
    jetty.stop()
    inputs.put(Input.Stop)
    stopped.waitUntilTrue()

  private def webSocketHandler(): WebSocketUpgradeHandler =
    val handler = WebSocketUpgradeHandler.from(jetty, container =>
      container.setMaxTextMessageSize(MaxMessageBytes)
      container.setIdleTimeout(limits.idle)
      container.addMapping("/ws", (request, response, callback) =>
        // Web browsers always say which page a connection comes from. Other clients do not have to.
        val origin = Option(request.getHeaders.get(HttpHeader.ORIGIN))
        val place = placeOf(request)
        def refuse(status: Int): Null =
          Response.writeError(request, response, callback, status)
          null
        if !origin.forall(_ == config.origin) then refuse(HttpStatus.FORBIDDEN_403)
        else if !visitors.isWelcome(place) then refuse(HttpStatus.TOO_MANY_REQUESTS_429)
        else Listener(place)
      )
    )
    handler.setHandler(WebClientHandler(config.origin)) // for everything that is not a WebSocket
    handler

  private def placeOf(request: Request): Visitors.Place =
    val forwarded = Option.when(config.isBehindProxy)(request.getHeaders.getValuesList("X-Forwarded-For"))
      .filterNot(_.isEmpty).map(_.getLast)
    Visitors.Place.of(Request.getRemoteAddr(request), forwarded)

  /** Runs in threads owned by Jetty, so it only puts things in the queue. The next message is not read until this one is
    * taken care of (see `demand` below), so a client cannot fill the queue.
    */
  private class Listener(place: Visitors.Place) extends Session.Listener.Abstract:
    private val id = ConnectionId(nextNr.getAndIncrement())
    override def onWebSocketOpen(session: Session): Unit =
      super.onWebSocketOpen(session)
      // Asked again here, since many can have been let in at the same moment.
      if visitors.enter(place, id) then inputs.put(Input.Opened(id, session, place)) else session.disconnect()
    override def onWebSocketText(json: String): Unit = inputs.put(Input.Received(id, json))
    override def onWebSocketPong(payload: ByteBuffer): Unit = inputs.put(Input.Answered(id))
    override def onWebSocketBinary(payload: ByteBuffer, callback: Callback): Unit =
      callback.succeed()
      getSession.close(StatusCode.BAD_DATA, "text only", Callback.NOOP)
    override def onWebSocketClose(code: Int, reason: String, callback: Callback): Unit =
      left()
      callback.succeed()
    override def onWebSocketError(cause: Throwable): Unit = left()
    private def left(): Unit =
      visitors.leave(place, id)
      inputs.put(Input.Closed(id))

  /** The only place where the state changes. */
  private def ownState(): Unit =
    val core = Core(env, canMail = sendMail.isDefined, build = build, purgeAfterDays = config.purgeAfterDays)
    val clients = mutable.Map.empty[ConnectionId, ConnectedClient]
    var state = initial
    var purgedAt = System.nanoTime()

    /** What was edited or deleted long enough ago. */
    def purge(): Unit =
      purgedAt = System.nanoTime()
      val until = Millis(env.now().value - Duration.ofDays(config.purgeAfterDays).toMillis)
      try store.purge(state.logs, until)
      catch case NonFatal(e) => throw CannotSave(e)

    def save(effect: Effect): Unit =
      try effect match
        case Effect.SaveChange(change)        => store.save(change)
        case Effect.SaveEntry(leaf, entry)    => store.save(leaf, entry)
        case Effect.SaveBookmark(moved)       => store.save(moved)
        case Effect.SaveMails(mails)          => store.save(mails)
        case _: (Effect.Send | Effect.Close | Effect.SendMail | Effect.MakeMailLinks) => ()
      catch case NonFatal(e) => throw CannotSave(e)

    def tell(effect: Effect): Unit = effect match
      case Effect.Send(to, message)                    => clients.get(to).foreach(c => send(c.session, Json.encode(message)))
      case Effect.Close(id)                            => clients.get(id).foreach(c => close(c.session))
      case Effect.SendMail(mail)                       => sendMail.foreach(_(mail))
      case Effect.MakeMailLinks(address, language)     => inputs.put(Input.MakeMailLinks(address, language))
      case _: (Effect.SaveChange | Effect.SaveEntry | Effect.SaveBookmark | Effect.SaveMails) => ()

    def tick(): Unit =
      visitors.tidy()
      for (id, client) <- clients do
        val mayStay = state.connections.get(id).exists(_.mayStay)
        val now = System.nanoTime()
        val isTooLate = !mayStay && now - client.openedAt > limits.signIn.toNanos
        val isGone = now - client.heardAt > limits.idle.toNanos
        // Not a polite close, since someone could then stay by not answering it.
        if isTooLate || isGone then client.session.disconnect()
        else client.session.sendPing(ByteBuffer.allocate(0), Callback.NOOP) // keeps the connection open

    def handle(input: Input): Unit = input match
      case Input.Opened(id, session, place) =>
        session.setMaxOutgoingFrames(MaxWaitingMessages)
        clients(id) = ConnectedClient(session, place)
        state = core.opened(state, id)
        session.demand()
      case Input.Received(id, json) =>
        val (next, effects) = core.receive(state, id, Json.decode[ToServer](json))
        effects.foreach(save)
        state = next
        // The next message is not read until the last answer has been sent. Otherwise a client that asks for much and
        // does not read the answers would fill the memory.
        val lastAnswer = effects.lastIndexWhere { case Effect.Send(`id`, _) => true; case _ => false }
        for (effect, i) <- effects.zipWithIndex if i != lastAnswer do tell(effect)
        for client <- clients.get(id) do
          client.heardAt = System.nanoTime()
          effects.lift(lastAnswer) match
            case Some(Effect.Send(_, message)) =>
              val mayGoOn = !isAttempt(message) || visitors.mayTryAgain(client.place)
              send(client.session, Json.encode(message),
                whenSent = if mayGoOn then client.session.demand() else client.session.disconnect())
            case _                             => client.session.demand()
      case Input.Answered(id) =>
        for client <- clients.get(id) do
          client.heardAt = System.nanoTime()
          client.session.demand()
      case Input.Closed(id) =>
        clients.remove(id)
        state = core.closed(state, id)
      case Input.MakeMailLinks(address, language) =>
        val (next, effects) = core.mailLinks(state, address, language)
        effects.foreach(save)
        state = next
        effects.foreach(tell)
      case Input.Tick =>
        tick()
        if System.nanoTime() - purgedAt > limits.purge.toNanos then purge()
      case Input.Stop => ()

    /** An unexpected error in a message must not disturb anyone but the client that sent it. */
    def handleOrDisconnect(input: Input): Unit =
      try handle(input)
      catch
        case e: CannotSave => throw e
        case NonFatal(e) =>
          onUnexpected(e)
          input match
            case Input.Opened(_, session, _) => session.disconnect()
            case Input.Received(id, _)    => clients.get(id).foreach(_.session.disconnect())
            case _                        => ()

    try
      purge()
      var input = inputs.takeOrWait()
      while input != Input.Stop do
        handleOrDisconnect(input)
        input = inputs.takeOrWait()
    catch case e => onFatal(e) // everything: could not save, or something is wrong with the JVM, such as no memory left
    finally stopped.setTrue()

  /** Something that a stranger should not be able to do again and again. */
  private def isAttempt(message: ToClient): Boolean = message match
    case _: ToClient.MailLinkAsked => true
    case ToClient.Failed(Reason.BadInvite | Reason.UnknownClient | Reason.BadSignature, _) => true
    case _                                                                                 => false

  // Jetty does not throw exceptions when a connection turns out to be closed. It tells the callback instead.

  /** A client that is too slow, so that too many messages wait to be sent, is disconnected. It can then connect again
    * and ask for what it has missed.
    */
  private def send(session: Session, json: String, whenSent: => Unit = ()): Unit =
    session.sendText(json, Callback.from(() => whenSent, _ => session.disconnect()))

  private def close(session: Session): Unit =
    session.close(StatusCode.NORMAL, "", Callback.NOOP)

object SnalloServer:
  /** The longest text, where each character is written in the longest way, fits with a margin. */
  val MaxMessageBytes = 32 * 1024
  val MaxWaitingMessages = 250

  /** @param tick   how often the server checks that clients are still there
    * @param idle   a client that has not been heard from for this long is disconnected
    * @param signIn a client that has neither signed in nor shown an invitation after this long is disconnected
    * @param purge  how often the server removes what was deleted long enough ago. It also does so when it starts
    * @param connectionsPerPlace how many connections there can be from one address at the same time
    * @param failuresPerPlace    after this many failed attempts to sign in during `failurePeriod`, an address has to wait
    */
  case class Limits(
    tick: Duration = Duration.ofSeconds(25),
    idle: Duration = Duration.ofSeconds(75),
    signIn: Duration = Duration.ofSeconds(60),
    purge: Duration = Duration.ofHours(1),
    // A group of friends on the same wifi can have one address together.
    connectionsPerPlace: Int = 100,
    failuresPerPlace: Int = 30,
    failurePeriod: Duration = Duration.ofMinutes(1),
  )
