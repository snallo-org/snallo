package snallo.client

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js

class DeviceKeySuite extends munit.FunSuite:

  test("deviceKey: signatures and keys have the form that the server expects, and the private key cannot be read"):
    for
      key       <- DeviceKey.create()
      other     <- DeviceKey.create()
      signature <- key.sign("snallo-1:abc")
      refused   <- js.Dynamic.global.crypto.subtle.exportKey("pkcs8", key.pair.privateKey).asInstanceOf[js.Promise[js.Any]].toFuture.failed
    yield
      assertEquals(java.util.Base64.getDecoder.decode(signature.value).length, 64)
      assertEquals(java.util.Base64.getDecoder.decode(key.publicKey.value).length, 91)
      assertNotEquals(key.publicKey, other.publicKey)
      assert(refused != null)
