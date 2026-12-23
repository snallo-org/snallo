package snallo.server

import snallo.*
import java.nio.charset.StandardCharsets.UTF_8
import java.security.KeyPairGenerator
import java.security.spec.ECGenParameterSpec
import java.util.Base64

/** Has a key and signs in the same way as a web browser does. */
class TestDevice(curve: String = "secp256r1"):
  private val keys =
    val generator = KeyPairGenerator.getInstance("EC")
    generator.initialize(ECGenParameterSpec(curve))
    generator.generateKeyPair()

  val key: PublicKey = PublicKey(Base64.getEncoder.encodeToString(keys.getPublic.getEncoded))

  def sign(challenge: Challenge): Signature =
    val signer = java.security.Signature.getInstance("SHA256withECDSAinP1363Format")
    signer.initSign(keys.getPrivate)
    signer.update(s"snallo-1:${challenge.value}".getBytes(UTF_8))
    Signature(Base64.getEncoder.encodeToString(signer.sign()))
