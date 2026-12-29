package snallo.server

import language.experimental.safe
import snallo.*

/** Something that the core wants to have sent by mail.
  * @param language as in web browsers, such as sv
  */
enum Mail(val to: String, val language: String):
  /** @param userId who wants to use this address */
  case Code(address: String, inLanguage: String, userId: UserId, code: String) extends Mail(address, inLanguage)
  /** One link for each Snallian who has this address. */
  case Links(address: String, inLanguage: String, links: Seq[(UserId, InviteCode)]) extends Mail(address, inLanguage)

  /** @param linkWith the address of the page that takes care of an invitation
    * @return subject and text
    */
  def write(linkWith: InviteCode => String): (String, String) =
    val texts = if language == "sv" then SwedishMail else EnglishMail
    this match
      case Code(_, _, userId, code) => texts.code(userId.value, code)
      case Links(_, _, links)       => texts.links(links.map((userId, code) => s"${userId.value}: ${linkWith(code)}").mkString("\n"))

private trait MailTexts:
  def code(userId: String, code: String): (String, String)
  def links(links: String): (String, String)

// Nothing that a user has written is in the mails, except the userid, which only has harmless letters.

private object EnglishMail extends MailTexts:
  def code(userId: String, code: String) = ("Your code for snallo", s"""Hi!
    |
    |$userId wants to use this mail address on snallo. The code is:
    |
    |$code
    |
    |Write it in the settings of snallo within ${Protocol.MailCodeMinutes} minutes. Never give it to anyone else.
    |
    |If it was not you, you do not have to do anything. Somebody may have written the wrong address.
    |""".stripMargin)
  def links(links: String) = ("Your way back to snallo", s"""Hi!
    |
    |Someone, hopefully you, has asked for a way back to snallo. Open the link in the web browser where you want to use snallo:
    |
    |$links
    |
    |If it opens somewhere else, do not use it there. Copy it, and paste it on the first page of snallo in the right web browser.
    |
    |It works once, within ${Protocol.MailLinkMinutes} minutes. Do not pass it on: whoever opens it gets in as you.
    |
    |If it was not you, you do not have to do anything. Nobody gets in without the link.
    |""".stripMargin)

private object SwedishMail extends MailTexts:
  def code(userId: String, code: String) = ("Din kod till snallo", s"""Hej!
    |
    |$userId vill använda den här mejladressen på snallo. Koden är:
    |
    |$code
    |
    |Skriv den i inställningarna på snallo inom ${Protocol.MailCodeMinutes} minuter. Ge den aldrig till någon annan.
    |
    |Om det inte var du behöver du inte göra något. Någon kan ha skrivit fel adress.
    |""".stripMargin)
  def links(links: String) = ("Din väg tillbaka till snallo", s"""Hej!
    |
    |Någon, förhoppningsvis du, har bett om en väg tillbaka till snallo. Öppna länken i den webbläsare där du vill använda snallo:
    |
    |$links
    |
    |Om den öppnas någon annanstans, använd den inte där. Kopiera den, och klistra in den på snallos första sida i rätt webbläsare.
    |
    |Den fungerar en gång, inom ${Protocol.MailLinkMinutes} minuter. Skicka den inte vidare: den som öppnar den kommer in som du.
    |
    |Om det inte var du behöver du inte göra något. Ingen kommer in utan länken.
    |""".stripMargin)
