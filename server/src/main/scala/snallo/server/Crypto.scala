package snallo.server

import snallo.*
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{AlgorithmParameters, GeneralSecurityException, KeyFactory, MessageDigest, SecureRandom}
import java.security.interfaces.ECPublicKey
import java.security.spec.{ECGenParameterSpec, ECParameterSpec, X509EncodedKeySpec}
import java.util.Base64

/** Only uses cryptography that is built into the JVM. */
object Crypto:
  private val random = SecureRandom()

  private val p256: ECParameterSpec =
    val parameters = AlgorithmParameters.getInstance("EC")
    parameters.init(ECGenParameterSpec("secp256r1"))
    parameters.getParameterSpec(classOf[ECParameterSpec])

  /** Random text that can be used in links and file names. */
  def randomText(nbrOfBytes: Int): String =
    val bytes = new Array[Byte](nbrOfBytes)
    random.nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)

  /** Good enough for long random codes, but not for passwords that people have chosen. */
  def hash(code: InviteCode): String =
    val digest = MessageDigest.getInstance("SHA-256").digest(code.value.getBytes(UTF_8))
    Base64.getUrlEncoder.withoutPadding.encodeToString(digest)

  /** What a device signs. The prefix makes the signature useless for anything else than signing in to snallo. */
  def textToSign(challenge: Challenge): String = s"snallo-1:${challenge.value}"

  /** False also if the key or the signature is not even well-formed. */
  def isSigned(challenge: Challenge, key: PublicKey, signature: Signature): Boolean =
    try
      val publicKey = KeyFactory.getInstance("EC")
        .generatePublic(X509EncodedKeySpec(Base64.getDecoder.decode(key.value)))
        .asInstanceOf[ECPublicKey]
      val isP256 = publicKey.getParams.getCurve == p256.getCurve && publicKey.getParams.getOrder == p256.getOrder
      val verifier = java.security.Signature.getInstance("SHA256withECDSAinP1363Format")
      verifier.initVerify(publicKey)
      verifier.update(textToSign(challenge).getBytes(UTF_8))
      isP256 && verifier.verify(Base64.getDecoder.decode(signature.value))
    catch
      case _: IllegalArgumentException => false // not Base64
      case _: GeneralSecurityException => false // not a key, or not a signature
