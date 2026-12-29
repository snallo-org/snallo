package snallo.server

import language.experimental.safe
import snallo.Millis

/** Remembers when mails were sent the last day and night, in milliseconds as in `Millis`, so that
  * nobody can use snallo to fill the inbox of someone else.
  * It is forgotten when the server is restarted.
  */
case class MailQuota(sent: Vector[(String, Long)] = Vector.empty):
  /** None if there have been too many already.
    * @param limits what to count, and how many there can be of it
    */
  def withOneMore(now: Millis, limits: (String, Int)*): Option[MailQuota] =
    val recent: Vector[(String, Long)] = sent.filter((_, at) => now.value - at < MailQuota.Period)
    val isOk = limits.forall((what, max) => recent.count(_._1 == what) < max)
    Option.when(isOk)(MailQuota(recent ++ limits.map((what, _) => (what, now.value))))

object MailQuota:
  private val Period = 24L * 60 * 60 * 1000

  /** For everyone together. It protects the reputation of the address that snallo sends from. */
  val MaxInTotal = 200
