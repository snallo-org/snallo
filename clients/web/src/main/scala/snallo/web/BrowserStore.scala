package snallo.web

import snallo.*
import snallo.Json.given
import snallo.client.{DeviceKey, DeviceStore, Outgoing, Saved, SavedAccess}
import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/** Keeps the key in IndexedDB, which can store a private key without showing it to anyone. */
object BrowserStore extends DeviceStore:
  private val DatabaseName = "snallo"
  private val StoreName = "device"
  private val OnlyOne = "this"

  def load(): Future[Option[Saved]] =
    for
      db    <- open()
      found <- answer(db.transaction(StoreName, dom.IDBTransactionMode.readonly).objectStore(StoreName).get(OnlyOne))
    yield
      db.close()
      Option(found.asInstanceOf[js.Dynamic]).filterNot(js.isUndefined).filterNot(r => js.isUndefined(r.pair)).map: record =>
        val device = record.device.asInstanceOf[js.UndefOr[String]].toOption
        Saved(
          DeviceKey(record.pair, PublicKey(record.publicKey.asInstanceOf[String])),
          SavedAccess(InviteCode(record.code.asInstanceOf[String]), device.map(DeviceId(_))),
        )

  def save(saved: Saved): Future[Unit] =
    val record = js.Dynamic.literal(
      pair = saved.key.pair,
      publicKey = saved.key.publicKey.value,
      code = saved.access.code.value,
    )
    saved.access.device.foreach(d => record.updateDynamic("device")(d.value))
    open().flatMap: db =>
      val isDone = Promise[Unit]()
      val transaction = db.transaction(StoreName, dom.IDBTransactionMode.readwrite)
      transaction.oncomplete = _ => { db.close(); isDone.success(()) }
      transaction.onabort = _ => { db.close(); isDone.failure(Exception("IndexedDB aborted")) }
      transaction.objectStore(StoreName).put(record, OnlyOne)
      isDone.future

  private val UnsentStart = "snallo.unsent."

  // One item for each message, so that two tabs do not overwrite the messages of each other.
  def loadUnsent(): Vector[Outgoing] =
    val storage = dom.window.localStorage
    val found =
      for
        i    <- (0 until storage.length).toVector
        key  <- Option(storage.key(i)) if key.startsWith(UnsentStart)
        text <- Option(storage.getItem(key))
        (at, json) = text.span(_ != ' ')
        case ToServer.Post(channel, sendId, content) <- Json.decode[ToServer](json)
      yield (at.toDoubleOption.getOrElse(0.0), Outgoing(channel, sendId, content))
    found.sortBy(_._1).map(_._2)

  def addUnsent(outgoing: Outgoing): Unit =
    val post: ToServer = ToServer.Post(outgoing.channel, outgoing.sendId, outgoing.content)
    // With parts of milliseconds, so that messages that are written quickly also keep their order.
    val at = dom.window.performance.asInstanceOf[js.Dynamic].timeOrigin.asInstanceOf[Double] + dom.window.performance.now()
    store(UnsentStart + outgoing.sendId.value, s"$at ${Json.encode(post)}")

  def removeUnsent(sendId: SendId): Unit = dom.window.localStorage.removeItem(UnsentStart + sendId.value)

  private def draftKey(channel: ChannelId) = s"snallo.draft.${channel.value}"
  def loadDraft(channel: ChannelId): String = Option(dom.window.localStorage.getItem(draftKey(channel))).getOrElse("")
  def saveDraft(channel: ChannelId, text: String): Unit =
    if text.isEmpty then dom.window.localStorage.removeItem(draftKey(channel)) else store(draftKey(channel), text)

  private val LanguageKey = "snallo.language"
  /** Also used before we know if this web browser lets us store anything at all. */
  def loadLanguage(): Option[Language] =
    try Option(dom.window.localStorage.getItem(LanguageKey)).flatMap(Language.withCode)
    catch case _: js.JavaScriptException => None
  def saveLanguage(language: Option[Language]): Unit = language match
    case Some(l) => store(LanguageKey, l.code)
    case None =>
      try dom.window.localStorage.removeItem(LanguageKey)
      catch case _: js.JavaScriptException => ()

  /** If the storage is full, the text is only kept in memory, which is better than not being able to write. */
  private def store(key: String, text: String): Unit =
    try dom.window.localStorage.setItem(key, text)
    catch case _: js.JavaScriptException => ()

  private def open(): Future[dom.IDBDatabase] = Future.unit.flatMap: _ =>
    val opened = dom.window.indexedDB.get.open(DatabaseName, 1)
    opened.onupgradeneeded = _ => opened.result.createObjectStore(StoreName)
    answer(opened)

  private def answer[A](request: dom.IDBRequest[?, A]): Future[A] =
    val result = Promise[A]()
    request.onsuccess = _ => result.success(request.result)
    request.onerror = _ => result.failure(Exception(s"IndexedDB: ${request.error}"))
    result.future
