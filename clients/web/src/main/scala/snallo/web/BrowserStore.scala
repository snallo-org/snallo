package snallo.web

import snallo.*
import snallo.client.{DeviceKey, DeviceStore, Saved, SavedAccess}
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
      Option(found.asInstanceOf[js.Dynamic]).filterNot(js.isUndefined).map: record =>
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

  private def open(): Future[dom.IDBDatabase] = Future.unit.flatMap: _ =>
    val opened = dom.window.indexedDB.get.open(DatabaseName, 1)
    opened.onupgradeneeded = _ => opened.result.createObjectStore(StoreName)
    answer(opened)

  private def answer[A](request: dom.IDBRequest[?, A]): Future[A] =
    val result = Promise[A]()
    request.onsuccess = _ => result.success(request.result)
    request.onerror = _ => result.failure(Exception(s"IndexedDB: ${request.error}"))
    result.future
