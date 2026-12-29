package snallo.web

import language.experimental.safe
import snallo.{Protocol, Reason}
import snallo.client.{Link, Notice}

/** A language that the web client can be shown in. To add one, write its `Texts` below and add a case here.
  * @param code as in web browsers and HTML, without a region
  * @param name in the language itself, so that those who need it can find it
  */
enum Language(val code: String, val name: String, val texts: Texts):
  case English extends Language("en", "English", EnglishTexts)
  case Swedish extends Language("sv", "Svenska", SwedishTexts)

  /** The variant that the web browser prefers, such as en-GB. It decides how dates are written. */
  def variant(preferred: Seq[String]): String = preferred.find(Language.codeOf(_) == code).getOrElse(code)

object Language:
  def withCode(code: String): Option[Language] = values.find(_.code == code)

  /** The first one that we have. The languages of a web browser are ordered, with the best one first. */
  def best(preferred: Seq[String]): Language = preferred.flatMap(p => withCode(codeOf(p))).headOption.getOrElse(English)

  private def codeOf(variant: String): String = variant.takeWhile(_ != '-').toLowerCase

/** Everything the web client says. The compiler notices if a language lacks something. */
trait Texts:
  def welcome: String
  def join: String
  def joinHow: String
  def joinWhere: String
  def earlyVersion: String

  def needInvitation: String
  def needInvitationHow: String
  def starting: String
  def joining: String
  def cannotSave: String
  def cannotSaveHow: String
  def tryAgain: String
  /** A title, and what to do about it. */
  def refused(reason: Reason): (String, String)
  def status(link: Link): String

  def members: String
  def backToChat: String
  def you: String
  def addClient: String
  def inviteSomeone: String
  def nameOfNew: String
  def createLink: String
  def linkFor(name: String): String
  def linkHow(name: String): String
  def copy: String
  def copied: String
  def share: String
  def close: String
  def notice(notice: Notice): String

  def tooLong(nbrOfCharacters: Int): String
  def earlier: String
  def noSnalls: String
  def newSnalls: String
  def writeSnall: String
  def send: String
  def sending: String
  def waitsForConnection: String
  def notSent: String
  def remove: String
  def unknown: String

  def settings: String
  def chooseLanguage: String
  def sameAsBrowser(language: String): String

object EnglishTexts extends Texts:
  val welcome      = "Welcome to snallo"
  val join         = "Join"
  val joinHow      = "You have been invited. The link works once, and then snallo remembers you in this web browser, without a password."
  val joinWhere    = "Did the link open inside another app? Then open it in your usual web browser before you join."
  val earlyVersion = "This is an early test version. What you write is not end-to-end encrypted: whoever runs the server can read it."

  val needInvitation    = "You need an invitation"
  val needInvitationHow = "Ask someone who uses snallo to send you a link, and open it in this web browser."
  val starting          = "Starting…"
  val joining           = "Joining…"
  val cannotSave        = "snallo cannot be used here"
  val cannotSaveHow     = "This web browser does not let snallo save the key it needs. Try an ordinary window instead of a private one, or another web browser."
  val tryAgain          = "Try again"

  def refused(reason: Reason) = reason match
    case Reason.BadInvite    => ("This link cannot be used", "It has already been used, it is too old, or it is not complete. Ask for a new one.")
    case Reason.WrongVersion => ("There is a new version of snallo", "Load the page again to get it.")
    case _                   => ("snallo does not recognize this web browser", "Ask for a new link, and open it in this web browser.")

  def status(link: Link) = link match
    case Link.Online     => "Connected"
    case _: Link.Offline => "Not connected. Trying again soon."
    case _               => "Connecting…"

  val members       = "Members"
  val backToChat    = "Back"
  val you           = "you"
  val addClient     = "Add client"
  val inviteSomeone = "Invite someone"
  val nameOfNew     = "Name"
  val createLink    = "Create link"
  def linkFor(name: String) = s"Link for $name"
  def linkHow(name: String) = s"Send it only to $name. It works once, within ${Protocol.InviteDays} days, and whoever opens it first gets in as $name. It is not shown again."
  val copy   = "Copy"
  val copied = "Copied"
  val share  = "Share"
  val close  = "Close"

  def notice(notice: Notice) = notice match
    case Notice.LinkNotUsed => "You already use snallo in this web browser, so the link was not used. It still works for the person it is meant for."
    case Notice.NotDone(Reason.NotAllowed) => "You are not allowed to do that."
    case Notice.NoAnswer                   => "The connection was lost before the link was ready. Try again when you are connected."
    case Notice.NotDone(_)                 => "That did not work."

  def tooLong(nbrOfCharacters: Int) = s"$nbrOfCharacters characters too long"
  val earlier      = "Show earlier snalls"
  val noSnalls     = "No snalls yet. A snall is a message on snallo. Write the first one!"
  val newSnalls    = "New snalls ↓"
  val writeSnall   = "Write a snall"
  val send         = "Snall"
  val sending      = "Sending…"
  val waitsForConnection = "Will be sent when you are connected"
  val notSent      = "Not sent"
  val remove       = "Remove"
  val unknown      = "Unknown"

  val settings       = "Settings"
  val chooseLanguage = "Language"
  def sameAsBrowser(language: String) = s"Same as the web browser ($language)"

object SwedishTexts extends Texts:
  val welcome      = "Välkommen till snallo"
  val join         = "Gå med"
  val joinHow      = "Du är inbjuden. Länken fungerar en gång, och sedan kommer snallo ihåg dig i den här webbläsaren, utan lösenord."
  val joinWhere    = "Öppnades länken inuti en annan app? Öppna den då i din vanliga webbläsare innan du går med."
  val earlyVersion = "Det här är en tidig testversion. Det du skriver är inte totalsträckskrypterat: den som sköter servern kan läsa det."

  val needInvitation    = "Du behöver en inbjudan"
  val needInvitationHow = "Be någon som använder snallo att skicka en länk till dig, och öppna den i den här webbläsaren."
  val starting          = "Startar…"
  val joining           = "Går med…"
  val cannotSave        = "snallo går inte att använda här"
  val cannotSaveHow     = "Den här webbläsaren låter inte snallo spara nyckeln som behövs. Prova ett vanligt fönster i stället för ett privat, eller en annan webbläsare."
  val tryAgain          = "Försök igen"

  def refused(reason: Reason) = reason match
    case Reason.BadInvite    => ("Länken går inte att använda", "Den är redan använd, för gammal eller inte fullständig. Be om en ny.")
    case Reason.WrongVersion => ("Det finns en ny version av snallo", "Ladda om sidan för att få den.")
    case _                   => ("snallo känner inte igen den här webbläsaren", "Be om en ny länk, och öppna den i den här webbläsaren.")

  def status(link: Link) = link match
    case Link.Online     => "Ansluten"
    case _: Link.Offline => "Inte ansluten. Försöker snart igen."
    case _               => "Ansluter…"

  val members       = "Medlemmar"
  val backToChat    = "Tillbaka"
  val you           = "du"
  val addClient     = "Lägg till klient"
  val inviteSomeone = "Bjud in någon"
  val nameOfNew     = "Namn"
  val createLink    = "Skapa länk"
  def linkFor(name: String) = s"Länk till $name"
  def linkHow(name: String) = s"Skicka den bara till $name. Den fungerar en gång, inom ${Protocol.InviteDays} dagar, och den som öppnar den först kommer in som $name. Den visas inte igen."
  val copy   = "Kopiera"
  val copied = "Kopierad"
  val share  = "Dela"
  val close  = "Stäng"

  def notice(notice: Notice) = notice match
    case Notice.LinkNotUsed => "Du använder redan snallo i den här webbläsaren, så länken användes inte. Den fungerar fortfarande för den som ska ha den."
    case Notice.NotDone(Reason.NotAllowed) => "Det får du inte göra."
    case Notice.NoAnswer                   => "Anslutningen bröts innan länken var klar. Försök igen när du är ansluten."
    case Notice.NotDone(_)                 => "Det gick inte."

  def tooLong(nbrOfCharacters: Int) = s"$nbrOfCharacters tecken för långt"
  val earlier      = "Visa tidigare snallar"
  val noSnalls     = "Inga snallar än. En snall är ett meddelande på snallo. Skriv den första!"
  val newSnalls    = "Nya snallar ↓"
  val writeSnall   = "Skriv en snall"
  val send         = "Snalla"
  val sending      = "Skickar…"
  val waitsForConnection = "Skickas när du är ansluten"
  val notSent      = "Inte skickat"
  val remove       = "Ta bort"
  val unknown      = "Okänd"

  val settings       = "Inställningar"
  val chooseLanguage = "Språk"
  def sameAsBrowser(language: String) = s"Samma som webbläsaren ($language)"
