package snallo.client

import snallo.*
import snallo.Json.given
import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}

/** The key of this client, and what is saved together with it. */
case class Saved(key: ClientKey, access: SavedAccess)

/** Where a client keeps its key: a web browser and a terminal do it in different ways. */
trait ClientStore:
  def load(): Future[Option[Saved]]
  /** Replaces what was saved before. It is safely saved when the Future is completed. */
  def save(saved: Saved): Future[Unit]
  /** Snalls that have been written but not confirmed, in the order they were written. */
  def loadUnsent(): Vector[Outgoing]
  def addUnsent(outgoing: Outgoing): Unit
  def removeUnsent(sendId: SendId): Unit
  /** How many clients the Snallian had the last time. */
  def loadNbrOfClients(): Option[Int]
  def saveNbrOfClients(nbrOfClients: Int): Unit

/** Performs what the core asks for: network, key and clock. JavaScript has a single thread, so nothing has to be protected.
  *
  * @param address      of the WebSocket, for example wss://app.snallo.org/ws
  * @param onChange     called every time the state has changed
  * @param onForgetLink called when the link that was opened is not needed any more
  * @param onNewBuild   called when the server has another build of snallo, which is told if it is known
  */
class ClientRunner(address: String, store: ClientStore, onChange: ClientState => Unit, onForgetLink: () => Unit, onNewBuild: Option[String] => Unit):
  private var state = ClientState()
  private var socket = Option.empty[dom.WebSocket]
  private var saved = Option.empty[Saved]

  /** @param code  from the link that was opened, if any
    * @param place from the address of the page, if any
    */
  def start(code: Option[InviteCode], place: Option[Path]): Unit =
    // Some web browsers have at times never answered.
    val tooLate = Promise[Option[Saved]]()
    js.timers.setTimeout(10_000)(tooLate.tryFailure(Exception("no answer from the storage")))
    Future.firstCompletedOf(Seq(store.load(), tooLate.future)).onComplete:
      case Success(found) =>
        saved = found
        val unsent = store.loadUnsent()
        state = state.copy(outbox = unsent)
        receive(Input.Started(found.map(_.access), code, place, unsent, store.loadNbrOfClients()))
        js.timers.setInterval(1000)(receive(Input.Tick))
      case Failure(e) => // for example a private window in some web browsers
        report("The key could not be read", e)
        receive(Input.KeyNotSaved)

  def receive(input: Input): Unit =
    val (next, effects) = ClientCore.receive(state, input, now = js.Date.now().toLong)
    val isChanged = next != state
    val (before, after) = (state.outbox.map(_.sendId).toSet, next.outbox.map(_.sendId).toSet)
    next.outbox.filterNot(o => before(o.sendId)).foreach(store.addUnsent)
    (before -- after).foreach(store.removeUnsent)
    if next.nbrOfKnownClients != state.nbrOfKnownClients then next.nbrOfKnownClients.foreach(store.saveNbrOfClients)
    state = next
    if isChanged then onChange(state)
    effects.foreach(perform)

  private def perform(effect: Effect): Unit = effect match
    case Effect.Connect       => connect()
    case Effect.Disconnect    => disconnect()
    case Effect.Send(message) =>
      // If the connection is being closed the message is lost, but the client asks again when it is back.
      socket.filter(_.readyState == dom.WebSocket.OPEN).foreach(_.send(Json.encode(message)))

    case Effect.Sign(challenge) =>
      for Saved(key, _) <- saved do
        Future.unit.flatMap(_ => key.sign(Protocol.textToSign(challenge))).onComplete:
          case Success(signature) => receive(Input.Signed(challenge, key.publicKey, signature))
          case Failure(e)         => 
            report("Could not sign", e)
            receive(Input.CannotSign)

    case Effect.CreateKey(code) =>
      store.load().flatMap: found =>
        // Another tab may have joined in the meantime, or be about to with the same link. Its key must not be replaced.
        val isInUse = found.exists(f => f.access.client.isDefined || f.access.code == code)
        if isInUse && found.map(_.access) != saved.map(_.access) then
          saved = found
          Future.successful(Input.Started(found.map(_.access), Some(code)))
        else
          for
            key <- ClientKey.create()
            next = Saved(key, SavedAccess(code, client = None))
            _   <- store.save(next)
          yield
            saved = Some(next)
            Input.KeySaved(code)
      .onComplete:
        case Success(input) => receive(input)
        case Failure(e) =>
          report("The key could not be saved", e)
          receive(Input.KeyNotSaved)

    case Effect.SaveClient(client) =>
      for old <- saved do
        val next = old.copy(access = old.access.copy(client = Some(client)))
        saved = Some(next)
        // If it fails, the client joins again with the same key the next time, which is allowed.
        store.save(next).failed.foreach(report("The client could not be saved", _))

    case Effect.ForgetLink => onForgetLink()

    case Effect.LoadAgain(build) => onNewBuild(build)

  private def connect(): Unit =
    disconnect()
    val opened = dom.WebSocket(address)
    socket = Some(opened)
    // Events from a connection that has been replaced are ignored.
    def ifCurrent(input: => Input): Unit = if socket.contains(opened) then receive(input)
    opened.onopen = _ => ifCurrent(Input.Opened)
    opened.onclose = _ => ifCurrent { socket = None; Input.Closed }
    opened.onmessage = event =>
      // A message of an unknown type is ignored, since the server may be newer than the client.
      Json.decode[ToClient](event.data.toString).foreach(message => ifCurrent(Input.Received(message)))

  private def disconnect(): Unit =
    val old = socket
    socket = None
    old.foreach(_.close())

  /** For the developer. Never contains what Snallians have written. */
  private def report(what: String, e: Throwable): Unit = dom.console.error(s"$what: ${e.getMessage}")
