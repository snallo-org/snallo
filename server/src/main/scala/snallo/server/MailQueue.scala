package snallo.server

/** Sends one mail at a time while the server does other things, since a mail server can take its time.
  * What waits here is lost if the server stops, and the user then asks again.
  */
class MailQueue(mailer: Mailer, config: Config, onProblem: String => Unit):
  private val waiting = Concurrent.MutableFifoSeq[Mail]()

  /** Returns at once. */
  def put(mail: Mail): Unit = waiting.put(mail)

  /** Each mail has a thread of its own, so that a bug that stops one of them does not stop those that come after. */
  def start(): Unit = Concurrent.run("mails"):
    while true do
      val mail = waiting.takeOrWait()
      Concurrent.run("mail")(send(mail)).join()

  private def send(mail: Mail): Unit =
    val (subject, text) = mail.write(config.inviteLink)
    // The mail server may repeat the address, which must not end up in the log.
    for problem <- mailer.send(mail.to, subject, text).left do
      onProblem(problem.replaceAll(s"(?i)${java.util.regex.Pattern.quote(mail.to)}", "(address)"))
