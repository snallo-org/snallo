package snallo.client

import snallo.*
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.typedarray.{ArrayBuffer, TypedArrayBuffer}

/** The key pair of a device. The private key cannot be read, not even by snallo: it can only be used to sign.
  *
  * @param pair a CryptoKeyPair, as Web Crypto calls it, which can be saved in the storage of the web browser
  */
class DeviceKey(val pair: js.Dynamic, val publicKey: PublicKey):

  /** ECDSA with P-256 and SHA-256, written in Base64. */
  def sign(text: String): Future[Signature] =
    val algorithm = js.Dynamic.literal(name = "ECDSA", hash = "SHA-256")
    val bytes = js.Dynamic.newInstance(js.Dynamic.global.TextEncoder)().encode(text)
    DeviceKey.promised[ArrayBuffer](DeviceKey.subtle.sign(algorithm, pair.privateKey, bytes))
      .map(signature => Signature(DeviceKey.base64(signature)))

object DeviceKey:
  private def subtle: js.Dynamic = js.Dynamic.global.crypto.subtle

  /** The browser says no by throwing an exception if the page does not come over HTTPS or from localhost. */
  def create(): Future[DeviceKey] = Future.unit.flatMap: _ =>
    val algorithm = js.Dynamic.literal(name = "ECDSA", namedCurve = "P-256")
    for
      pair <- promised[js.Dynamic](subtle.generateKey(algorithm, false, js.Array("sign", "verify")))
      key  <- promised[ArrayBuffer](subtle.exportKey("spki", pair.publicKey))
    yield DeviceKey(pair, PublicKey(base64(key)))

  private def promised[A](result: js.Dynamic): Future[A] = result.asInstanceOf[js.Promise[A]].toFuture

  private def base64(buffer: ArrayBuffer): String =
    val bytes = new Array[Byte](buffer.byteLength)
    TypedArrayBuffer.wrap(buffer).get(bytes)
    java.util.Base64.getEncoder.encodeToString(bytes)
