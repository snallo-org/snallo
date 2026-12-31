package snallo.web

import snallo.*
import snallo.Json.given
import snallo.client.{ClientKey, ClientStore, Outgoing, Saved, SavedAccess}
import org.scalajs.dom
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/** Keeps the key in IndexedDB, which can store a private key without showing it to anyone. */
object BrowserStore extends ClientStore:
  private val DatabaseName = "snallo"
  /** Increase it when the content changes, and take care of what older versions have saved in `open`. */
  private val DatabaseVersion = 2
  private val StoreName = "client"
  private val OnlyOne = "this"

  def load(): Future[Option[Saved]] =
    for
      db    <- open()
      found <- answer(db.transaction(StoreName, dom.IDBTransactionMode.readonly).objectStore(StoreName).get(OnlyOne))
    yield
      db.close()
      Option(found.asInstanceOf[js.Dynamic]).filterNot(js.isUndefined).filterNot(r => js.isUndefined(r.pair)).map: record =>
        val client = record.client.asInstanceOf[js.UndefOr[String]].toOption
        Saved(
          ClientKey(record.pair, PublicKey(record.publicKey.asInstanceOf[String])),
          SavedAccess(InviteCode(record.code.asInstanceOf[String]), client.map(ClientId(_))),
        )

  def save(saved: Saved): Future[Unit] =
    val record = js.Dynamic.literal(
      pair = saved.key.pair,
      publicKey = saved.key.publicKey.value,
      code = saved.access.code.value,
    )
    saved.access.client.foreach(d => record.updateDynamic("client")(d.value))
    open().flatMap: db =>
      val isDone = Promise[Unit]()
      val transaction = db.transaction(StoreName, dom.IDBTransactionMode.readwrite)
      transaction.oncomplete = _ => { db.close(); isDone.success(()) }
      transaction.onabort = _ => { db.close(); isDone.failure(Exception("IndexedDB aborted")) }
      transaction.objectStore(StoreName).put(record, OnlyOne)
      if saved.access.client.isEmpty then askToKeep()
      isDone.future

  /** Otherwise the web browser may remove the key when it needs room. It decides by itself, or asks the user. */
  private def askToKeep(): Unit =
    val storage = dom.window.navigator.asInstanceOf[js.Dynamic].storage
    if !js.isUndefined(storage) && !js.isUndefined(storage.persist) then
      storage.persist().applyDynamic("catch")((_: js.Any) => ())

  private val UnsentStart = "snallo.unsent."

  // One item for each snall, so that two tabs do not overwrite the snalls of each other.
  def loadUnsent(): Vector[Outgoing] =
    val storage = dom.window.localStorage
    val found =
      for
        i    <- (0 until storage.length).toVector
        key  <- Option(storage.key(i)) if key.startsWith(UnsentStart)
        text <- Option(storage.getItem(key))
        (at, json) = text.span(_ != ' ')
        case ToServer.Snall(leaf, sendId, content) <- Json.decode[ToServer](json)
      yield (at.toDoubleOption.getOrElse(0.0), Outgoing(leaf, sendId, content))
    found.sortBy(_._1).map(_._2)

  def addUnsent(outgoing: Outgoing): Unit =
    val snall: ToServer = ToServer.Snall(outgoing.leaf, outgoing.sendId, outgoing.content)
    // With parts of milliseconds, so that snalls that are written quickly also keep their order.
    val at = dom.window.performance.asInstanceOf[js.Dynamic].timeOrigin.asInstanceOf[Double] + dom.window.performance.now()
    store(UnsentStart + outgoing.sendId.value, s"$at ${Json.encode(snall)}")

  def removeUnsent(sendId: SendId): Unit = dom.window.localStorage.removeItem(UnsentStart + sendId.value)

  private val NbrOfClientsKey = "snallo.clients"
  def loadNbrOfClients(): Option[Int] = Option(dom.window.localStorage.getItem(NbrOfClientsKey)).flatMap(_.toIntOption)
  def saveNbrOfClients(nbrOfClients: Int): Unit = store(NbrOfClientsKey, nbrOfClients.toString)

  private def draftKey(leaf: LeafId) = s"snallo.draft.${leaf.value}"
  def loadDraft(leaf: LeafId): String = Option(dom.window.localStorage.getItem(draftKey(leaf))).getOrElse("")
  def saveDraft(leaf: LeafId, text: String): Unit =
    if text.isEmpty then dom.window.localStorage.removeItem(draftKey(leaf)) else store(draftKey(leaf), text)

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

  /** If this web browser goes to this build for the first time in this tab. Not if it cannot be remembered.
    * @param change from which build, and to which
    */
  def isFirstTime(change: String): Boolean =
    val key = "snallo.loadedAgain"
    try
      val isFirst = dom.window.sessionStorage.getItem(key) != change
      dom.window.sessionStorage.setItem(key, change)
      isFirst
    catch case _: js.JavaScriptException => false

  /** If the storage is full, the text is only kept in memory, which is better than not being able to write. */
  private def store(key: String, text: String): Unit =
    try dom.window.localStorage.setItem(key, text)
    catch case _: js.JavaScriptException => ()

  private def open(): Future[dom.IDBDatabase] = Future.unit.flatMap: _ =>
    val opened = dom.window.indexedDB.get.open(DatabaseName, DatabaseVersion)
    opened.onupgradeneeded = _ =>
      // What version 1 saved is of no use, since the server of that time is gone with all its data.
      val old = opened.result.objectStoreNames
      (0 until old.length).map(old(_)).foreach(opened.result.deleteObjectStore)
      opened.result.createObjectStore(StoreName)
    answer(opened)

  private def answer[A](request: dom.IDBRequest[?, A]): Future[A] =
    val result = Promise[A]()
    request.onsuccess = _ => result.success(request.result)
    request.onerror = _ => result.failure(Exception(s"IndexedDB: ${request.error}"))
    result.future
