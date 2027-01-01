package snallo.web

import language.experimental.safe
import snallo.{Audience, Path, Protocol, Reason}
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
  def opening: String
  def welcome: String
  /** @param by nobody if the link comes from the one who runs the server */
  def invitedBy(by: Option[String], path: Option[Path]): String
  def yourName: String
  def firstAndLastName: String
  def userId: String
  def userIdLetters: String
  def userIdFree(userId: String): String
  /** Followed by a button with another one. */
  def userIdTaken(userId: String): String
  /** A button that makes the userid follow the name again. */
  def useSuggestion: String
  def userIdHow: String
  def join: String
  def joinHow: String
  def joinWhere(host: String): String
  def copyLink: String
  def earlyVersion: String
  def personalData: String
  /** Where it is explained. */
  def personalDataAddress: String
  def welcomeBack(name: String): String
  def newClientHow: String
  def useHere: String

  def needInvitation: String
  def needInvitationHow: String
  def haveLink: String
  def haveLinkHow: String
  def pasteHere: String
  def notALink: String
  def useLink: String
  def starting: String
  def joining: String
  def cannotSave: String
  def cannotSaveHow: String
  def tryAgain: String
  /** A title, and what to do about it. */
  def refused(reason: Reason): (String, String)
  def status(link: Link): String

  def goTo: String
  def choosePlace: String
  def unreadElsewhere: String
  def unread(nbr: Long): String
  def yours: String
  def invitedTo: String
  def forEveryone: String
  def newChannel: String
  def newChannelHow: String
  def nameOfChannel: String
  def whichBranch: String
  def create: String
  def nothingHere: String
  def nothingHereHow: String
  def goToMe: String
  def offerHow: String
  def notNow: String

  def members: String
  def whoCanSee(audience: Audience): String
  def backToChat: String
  def you: String
  def youAre: String
  def owner: String
  def addClient: String
  def inviteSomeone: String
  def nameOfNew: String
  def createLink: String
  def linkFor(name: String): String
  def linkHow(name: String): String
  def inviteGroup: String
  def atMost: String
  def createGroupLink: String
  def groupLink: String
  def groupLinkHow(maxNbrOfPeople: Int): String
  def groupStatus(nbrOfJoined: Int, maxNbrOfPeople: Int, until: String): String
  def directMessages: String
  def snallDirect: String
  def snallDirectWith(name: String): String
  def waitsForAnswer: String
  def askDirect(name: String): String
  def askDirectHow(name: String): String
  def directPrivacy: String
  def ask: String
  def asksDirect(name: String, userId: String): String
  def answerDirectHow(name: String): String
  def yes: String
  def noThanks: String
  def saidYes(name: String): String
  def notDirectYet(name: String): String
  def closeDirect: String
  def closeDirectHow: String
  def youHaveClosed: String
  def openDirectHow: String
  def openAgain: String
  /** @param byOther the name of the other one, if they have closed it */
  def closed(byMe: Boolean, byOther: Option[String]): String
  def rename: String
  def renameHow: String
  def doRename: String
  def moved(by: String, from: Path, to: Path): String
  def showLink: String
  def closeLink: String
  def clientLink: String
  def clientLinkHow: String
  def copy: String
  def copied: String
  def share: String
  def close: String
  def notice(notice: Notice): String

  def tooLong(nbrOfCharacters: Int): String
  def earlier: String
  /** Always at the top of one's own channel. */
  def onlyForMe: String
  def noSnalls(audience: Audience): String
  def newSnalls: String
  def writeSnall(audience: Audience): String
  def send: String
  def sending: String
  def waitsForConnection: String
  def notSent: String
  def remove: String
  def changeSnall: String
  def edit: String
  def edited: String
  def save: String
  def delete: String
  def deleteSnall: String
  /** @param purgeAfterDays how long the server keeps the text. Backups are kept for at most `MaxBackupDays` more */
  def deleteSnallHow(purgeAfterDays: Int): String
  def deletedSnall: String
  def unknown: String

  def settings: String
  def chooseLanguage: String
  def sameAsBrowser(language: String): String

  def mail: String
  def mailHow: String
  def mailAddress: String
  def mailKnown: String
  def removeMail: String
  def sendCode: String
  def codeSent(address: String): String
  def mailCode: String
  def confirm: String
  def cancel: String
  def mailProblem(reason: Reason): String
  def ownClients(nbrOfClients: Int, latest: String): String
  def wayBack: String
  def wayBackHow: String
  def sendLink: String
  def wayBackAsked(address: String): String
  def wayBackImpossible: String

object EnglishTexts extends Texts:
  val opening = "Opening your invitation…"
  val welcome = "Welcome to snallo"
  def invitedBy(by: Option[String], path: Option[Path]) =
    s"${by.fold("You are invited")(name => s"$name invites you")} to ${path.fold("snallo")(_.text)}."
  val yourName         = "Your name"
  val firstAndLastName = "First and last name"
  val userId           = "Userid"
  val userIdLetters    = "The letters a-z, digits and _"
  def userIdFree(userId: String)  = s"$userId is free."
  def userIdTaken(userId: String) = s"$userId cannot be used. What about this one?"
  val useSuggestion = "Use the suggestion"
  val userIdHow = "All Snallians can see your name and your userid. The idea is that we use our real names, but if you have a reason not to, a made-up name is fine. The userid cannot be changed later."
  val join         = "Join"
  val joinHow      = "snallo then remembers you in this web browser, without a password. You do not need the link again."
  def joinWhere(host: String) = s"Did the link open inside another app, such as a chat? Then copy it, and paste it at $host in your usual web browser instead."
  val copyLink     = "Copy the link"
  val earlyVersion = "This is an early test version. What you write is not end-to-end encrypted: whoever runs the server can read it."
  val personalData        = "What snallo does with your personal data (GDPR)"
  val personalDataAddress = "https://snallo.org/#gdpr"
  def welcomeBack(name: String) = s"Welcome back, $name"
  val newClientHow = "You can now use snallo here too. The link works once, and then snallo remembers you in this web browser."
  val useHere      = "Use snallo here"

  val needInvitation    = "You need an invitation"
  val needInvitationHow = "Ask someone who uses snallo to send you a link, and open it in this web browser."
  val haveLink          = "Do you have a link?"
  val haveLinkHow       = "If it opened in another app or web browser, copy it and paste it here."
  val pasteHere         = "Paste the link"
  val notALink          = "This does not look like a link to snallo. Copy all of it."
  val useLink           = "Use the link"
  val starting          = "Starting…"
  val joining           = "Joining…"
  val cannotSave        = "snallo cannot be used here"
  val cannotSaveHow     = "This web browser does not let snallo save the key it needs. Try an ordinary window instead of a private one, or another web browser."
  val tryAgain          = "Try again"

  def refused(reason: Reason) = reason match
    case Reason.BadInvite    => ("This link cannot be used", "It has already been used, it has been closed, it is too old, or it is not complete. Ask for a new one.")
    case Reason.WrongVersion => ("There is a new version of snallo", "Load the page again to get it.")
    case _                   => ("snallo does not recognize this web browser", "Ask for a new link, and open it in this web browser.")

  def status(link: Link) = link match
    case Link.Online     => "Connected"
    case _: Link.Offline => "Not connected. Trying again soon."
    case _               => "Connecting…"

  val goTo           = "Go to:"
  val choosePlace    = "Where do you want to go?"
  val unreadElsewhere   = "Unread snalls in other channels"
  def unread(nbr: Long) = s"$nbr unread"
  val yours          = "Yours"
  val invitedTo      = "Where you are a member"
  val forEveryone    = "For everyone"
  val newChannel     = "New channel"
  val newChannelHow  = "You own it, and only those you invite can see it."
  val nameOfChannel  = "Name of the channel"
  val whichBranch    = "Branch"
  val create         = "Create"
  val nothingHere    = "There is nothing here that you can see"
  val nothingHereHow = "Either it does not exist, or you are not a member. Ask someone who is for an invitation."
  val goToMe         = "Go to my own channel"
  val offerHow       = "The members will see your name and what you write there."
  val notNow         = "Not now"

  val members = "Members"
  def whoCanSee(audience: Audience) = audience match
    case Audience.OnlyMe   => "Only you. Nobody else can be invited here."
    case Audience.Everyone => "All Snallians can read and write here."
    case Audience.Members  => "Only the members."
  val backToChat    = "Back"
  val you           = "you"
  val youAre        = "You"
  val owner         = "owner"
  val addClient     = "Add client"
  val inviteSomeone = "Invite someone"
  val nameOfNew     = "Who is it for?"
  val createLink    = "Create link"
  def linkFor(name: String) = s"Link for $name"
  def linkHow(name: String) = s"Send it only to $name. It works once, within ${Protocol.InviteDays} days, and whoever opens it first gets in. It is not shown again."
  val inviteGroup     = "Invite a group"
  val atMost          = "At most this many people"
  val createGroupLink = "Create link for a group"
  val groupLink       = "Link for a group"
  def groupLinkHow(maxNbrOfPeople: Int) =
    s"Send it only to the group, for example by mail. Up to $maxNbrOfPeople can join with it, within ${Protocol.InviteDays} days. Whoever has the link can get in, so do not put it on a web page. You can see it again and close it under Members."
  def groupStatus(nbrOfJoined: Int, maxNbrOfPeople: Int, until: String) =
    s"$nbrOfJoined of $maxNbrOfPeople have joined with the link. It works until $until."
  val directMessages = "Direct messages"
  val snallDirect    = "Snall dm"
  def snallDirectWith(name: String) = s"Snall dm with $name"
  val waitsForAnswer = "No answer yet"
  def askDirect(name: String)    = s"Ask $name if you can snall each other directly?"
  def askDirectHow(name: String) = s"You get a channel for just the two of you if $name says yes. You can only ask once."
  val directPrivacy  = "Nobody else can be invited to it. But it is not end-to-end encrypted yet: whoever runs the server can read it."
  val ask            = "Ask"
  def asksDirect(name: String, userId: String) = s"$name ($userId) wants to snall you directly."
  def answerDirectHow(name: String) = s"If you say yes, you get a channel for just the two of you. Whoever runs the server can read it. If you say no, $name is not told."
  val yes            = "Yes"
  val noThanks       = "No, thanks"
  def saidYes(name: String) = s"$name said yes. Now you can snall each other directly."
  def notDirectYet(name: String) = s"You and $name do not snall each other directly yet."
  val closeDirect    = "Close the channel"
  val closeDirectHow = "Then neither of you can write here, but you can both read what is written. The other one sees that you have closed it. Only you can open it again."
  val youHaveClosed  = "You have closed the channel"
  val openDirectHow  = "Neither of you can write here. Only you can open it again."
  val openAgain      = "Open it again"
  def closed(byMe: Boolean, byOther: Option[String]) = (byMe, byOther) match
    case (true, Some(name))  => s"You and $name have both closed the channel. You can read here, but not write."
    case (false, Some(name)) => s"$name has closed the channel. You can read here, but not write."
    case _                   => "You have closed the channel. You can open it again under Members."
  val rename        = "Name of the channel"
  val renameHow     = "If you change it, old links and addresses still work."
  val doRename      = "Change the name"
  def moved(by: String, from: Path, to: Path) = s"$by changed the name of the channel from ${from.name} to ${to.name}"
  val showLink      = "Show the link"
  val closeLink     = "Close the link"
  val clientLink    = "Link for one more client"
  val clientLinkHow = s"Copy it, and paste it in the web browser where you want to use snallo, for example on your phone. If you tap it in a chat, it may open inside that app instead. It works once, within ${Protocol.InviteDays} days. Do not give it to anyone else: whoever opens it gets in as you."
  val copy   = "Copy"
  val copied = "Copied"
  val share  = "Share"
  val close  = "Close"

  def notice(notice: Notice) = notice match
    case Notice.LinkNotUsed => "You already use snallo in this web browser, so the link was not used. It still works for the person it is meant for."
    case Notice.NotDone(Reason.NotAllowed) => "You are not allowed to do that."
    case Notice.NotDone(Reason.PathTaken)  => "There is already something with that name."
    case Notice.NotDone(Reason.TooManyQuestions) => "You are already waiting for answers from many. You can ask more when some of them have said yes."
    case Notice.NotDone(Reason.BadInvite)  => "This link cannot be used. It has already been used, it has been closed, it is too old, or it is not complete."
    case Notice.NewClient                  => "You now use snallo in one more client. If you did not add it, tell the one who runs snallo right away: someone else may have got in as you."
    case Notice.NoAnswer                   => "The connection was lost before it was done. Try again when you are connected."
    case Notice.NotDone(_)                 => "That did not work."

  def tooLong(nbrOfCharacters: Int) = s"$nbrOfCharacters characters too long"
  val earlier      = "Show earlier snalls"
  val onlyForMe    = "Your own channel, for notes and other things to remember. You are the only member."
  def noSnalls(audience: Audience) = audience match
    case Audience.OnlyMe   => "No snalls yet. Write the first one, to remember something! Do not keep passwords here, since whoever runs the server could read them."
    case Audience.Members  => "No snalls yet. A snall is a message on snallo. Write the first one!"
    case Audience.Everyone => "No snalls yet. Ask for help with snallo here. All Snallians can read and answer."
  val newSnalls    = "New snalls ↓"
  def writeSnall(audience: Audience) = audience match
    case Audience.OnlyMe   => "Snall yourself"
    case Audience.Members  => "Write a snall"
    case Audience.Everyone => "Snall everyone"
  val send         = "Snall"
  val sending      = "Sending…"
  val waitsForConnection = "Will be sent when you are connected"
  val notSent      = "Not sent"
  val remove       = "Remove"
  val changeSnall  = "Change or copy your snall"
  val edit         = "Edit"
  val edited       = "edited"
  val save         = "Save"
  val delete       = "Delete"
  val deleteSnall  = "Delete your snall?"
  def deleteSnallHow(purgeAfterDays: Int) =
    val days = if purgeAfterDays == 1 then "1 day" else s"$purgeAfterDays days"
    s"Others see that a snall has been deleted, but not what it said. You cannot undo this. The text is removed from the server after $days, and from the backups within ${purgeAfterDays + Protocol.MaxBackupDays} days."
  val deletedSnall = "Deleted snall"
  val unknown      = "Unknown"

  val settings       = "Settings"
  val chooseLanguage = "Language"
  def sameAsBrowser(language: String) = s"Same as the web browser ($language)"

  val mail        = "Mail"
  val mailHow     = "With a mail address you can get back in if you lose all your clients, for example if you lose your phone. It is not required. Other Snallians cannot see it, but whoever runs the server can. Whoever can read your mail can also get in as you."
  val mailAddress = "Mail address"
  val mailKnown   = "If you lose all your clients, you can get a link here by mail."
  val removeMail  = "Remove the address"
  val sendCode    = "Send a code"
  def codeSent(address: String) = s"We have sent a code to $address. Write it here within ${Protocol.MailCodeMinutes} minutes. Look among the spam if it does not arrive."
  val mailCode    = "Code"
  val confirm     = "Confirm"
  val cancel      = "Cancel"
  def mailProblem(reason: Reason) = reason match
    case Reason.TooManyMails => "Too many mails have been sent. Try again tomorrow."
    case _                   => "The code is wrong or too old. After some attempts you need a new one."
  def ownClients(nbrOfClients: Int, latest: String) = s"You use snallo in $nbrOfClients clients. The latest was added on $latest."
  val wayBack     = "Have you used snallo before?"
  val wayBackHow  = "If you have told snallo your mail address, you can get a link that lets you in again."
  val sendLink    = "Send a link"
  def wayBackAsked(address: String) = s"If a Snallian has the address $address, a link is on its way there. It works once, within ${Protocol.MailLinkMinutes} minutes. Look among the spam if it does not arrive. Otherwise, ask the one who runs snallo."
  val wayBackImpossible = "snallo cannot send mail right now. Ask the one who runs snallo for a link."

object SwedishTexts extends Texts:
  val opening = "Öppnar din inbjudan…"
  val welcome = "Välkommen till snallo"
  def invitedBy(by: Option[String], path: Option[Path]) =
    s"${by.fold("Du är inbjuden")(name => s"$name bjuder in dig")} till ${path.fold("snallo")(_.text)}."
  val yourName         = "Ditt namn"
  val firstAndLastName = "För- och efternamn"
  val userId           = "Userid"
  val userIdLetters    = "Bokstäverna a-z, siffror och _"
  def userIdFree(userId: String)  = s"$userId är ledigt."
  def userIdTaken(userId: String) = s"$userId går inte att använda. Vad sägs om det här?"
  val useSuggestion = "Använd förslaget"
  val userIdHow = "Alla snallianer kan se ditt namn och ditt userid. Tanken är att alla har sitt riktiga namn, men har du skäl att inte ha det går det bra med ett påhittat. Ditt userid går inte att byta senare."
  val join         = "Gå med"
  val joinHow      = "Sedan kommer snallo ihåg dig i den här webbläsaren, utan lösenord. Du behöver inte länken igen."
  def joinWhere(host: String) = s"Öppnades länken inuti en annan app, till exempel en chatt? Kopiera den då, och klistra in den på $host i din vanliga webbläsare i stället."
  val copyLink     = "Kopiera länken"
  val earlyVersion = "Det här är en tidig testversion. Det du skriver är inte totalsträckskrypterat: den som sköter servern kan läsa det."
  val personalData        = "Vad snallo gör med dina personuppgifter (GDPR)"
  val personalDataAddress = "https://snallo.org/#gdpr-sv"
  def welcomeBack(name: String) = s"Välkommen tillbaka, $name"
  val newClientHow = "Nu kan du använda snallo här också. Länken fungerar en gång, och sedan kommer snallo ihåg dig i den här webbläsaren."
  val useHere      = "Använd snallo här"

  val needInvitation    = "Du behöver en inbjudan"
  val needInvitationHow = "Be någon som använder snallo att skicka en länk till dig, och öppna den i den här webbläsaren."
  val haveLink          = "Har du en länk?"
  val haveLinkHow       = "Om den öppnades i en annan app eller webbläsare kan du kopiera den och klistra in den här."
  val pasteHere         = "Klistra in länken"
  val notALink          = "Det här ser inte ut som en länk till snallo. Kopiera hela länken."
  val useLink           = "Använd länken"
  val starting          = "Startar…"
  val joining           = "Går med…"
  val cannotSave        = "snallo går inte att använda här"
  val cannotSaveHow     = "Den här webbläsaren låter inte snallo spara nyckeln som behövs. Prova ett vanligt fönster i stället för ett privat, eller en annan webbläsare."
  val tryAgain          = "Försök igen"

  def refused(reason: Reason) = reason match
    case Reason.BadInvite    => ("Länken går inte att använda", "Den är redan använd, stängd, för gammal eller inte fullständig. Be om en ny.")
    case Reason.WrongVersion => ("Det finns en ny version av snallo", "Ladda om sidan för att få den.")
    case _                   => ("snallo känner inte igen den här webbläsaren", "Be om en ny länk, och öppna den i den här webbläsaren.")

  def status(link: Link) = link match
    case Link.Online     => "Ansluten"
    case _: Link.Offline => "Inte ansluten. Försöker snart igen."
    case _               => "Ansluter…"

  val goTo           = "Gå till:"
  val choosePlace    = "Vart vill du gå?"
  val unreadElsewhere   = "Olästa snallar i andra kanaler"
  def unread(nbr: Long) = if nbr == 1 then "1 oläst" else s"$nbr olästa"
  val yours          = "Dina"
  val invitedTo      = "Där du är medlem"
  val forEveryone    = "För alla"
  val newChannel     = "Ny kanal"
  val newChannelHow  = "Du äger den, och bara de du bjuder in kan se den."
  val nameOfChannel  = "Kanalens namn"
  val whichBranch    = "Gren"
  val create         = "Skapa"
  val nothingHere    = "Här finns inget som du kan se"
  val nothingHereHow = "Antingen finns det inte, eller så är du inte medlem. Be någon som är det om en inbjudan."
  val goToMe         = "Gå till min egen kanal"
  val offerHow       = "Medlemmarna ser ditt namn och det du skriver där."
  val notNow         = "Inte nu"

  val members = "Medlemmar"
  def whoCanSee(audience: Audience) = audience match
    case Audience.OnlyMe   => "Bara du. Ingen annan kan bjudas in hit."
    case Audience.Everyone => "Alla snallianer kan läsa och skriva här."
    case Audience.Members  => "Bara medlemmarna."
  val backToChat    = "Tillbaka"
  val you           = "du"
  val youAre        = "Du"
  val owner         = "ägare"
  val addClient     = "Lägg till klient"
  val inviteSomeone = "Bjud in någon"
  val nameOfNew     = "Vem är den till?"
  val createLink    = "Skapa länk"
  def linkFor(name: String) = s"Länk till $name"
  def linkHow(name: String) = s"Skicka den bara till $name. Den fungerar en gång, inom ${Protocol.InviteDays} dagar, och den som öppnar den först kommer in. Den visas inte igen."
  val inviteGroup     = "Bjud in en grupp"
  val atMost          = "Högst så här många"
  val createGroupLink = "Skapa länk till en grupp"
  val groupLink       = "Länk till en grupp"
  def groupLinkHow(maxNbrOfPeople: Int) =
    s"Skicka den bara till gruppen, till exempel med mejl. Högst $maxNbrOfPeople kan gå med via den, inom ${Protocol.InviteDays} dagar. Den som har länken kommer in, så lägg inte ut den på en webbsida. Du kan se den igen och stänga den under Medlemmar."
  def groupStatus(nbrOfJoined: Int, maxNbrOfPeople: Int, until: String) =
    s"$nbrOfJoined av $maxNbrOfPeople har gått med via länken. Den fungerar till och med $until."
  val directMessages = "Direktmeddelanden"
  val snallDirect    = "Snalla dm"
  def snallDirectWith(name: String) = s"Snalla dm med $name"
  val waitsForAnswer = "Inget svar än"
  def askDirect(name: String)    = s"Fråga $name om ni kan snalla direkt med varandra?"
  def askDirectHow(name: String) = s"Ni får en kanal för bara er två om $name säger ja. Du kan bara fråga en gång."
  val directPrivacy  = "Ingen annan kan bjudas in dit. Men den är inte totalsträckskrypterad än: den som sköter servern kan läsa det ni skriver."
  val ask            = "Fråga"
  def asksDirect(name: String, userId: String) = s"$name ($userId) vill snalla direkt med dig."
  def answerDirectHow(name: String) = s"Om du säger ja får ni en kanal för bara er två. Den som sköter servern kan läsa den. Om du säger nej får $name inte veta det."
  val yes            = "Ja"
  val noThanks       = "Nej tack"
  def saidYes(name: String) = s"$name sa ja. Nu kan ni snalla direkt med varandra."
  def notDirectYet(name: String) = s"Du och $name snallar inte direkt med varandra än."
  val closeDirect    = "Stäng kanalen"
  val closeDirectHow = "Då kan ingen av er skriva här, men båda kan läsa det som står. Den andra ser att du har stängt den. Bara du kan öppna den igen."
  val youHaveClosed  = "Du har stängt kanalen"
  val openDirectHow  = "Ingen av er kan skriva här. Bara du kan öppna den igen."
  val openAgain      = "Öppna igen"
  def closed(byMe: Boolean, byOther: Option[String]) = (byMe, byOther) match
    case (true, Some(name))  => s"Både du och $name har stängt kanalen. Du kan läsa här, men inte skriva."
    case (false, Some(name)) => s"$name har stängt kanalen. Du kan läsa här, men inte skriva."
    case _                   => "Du har stängt kanalen. Du kan öppna den igen under Medlemmar."
  val rename        = "Kanalens namn"
  val renameHow     = "Om du byter namn fungerar gamla länkar och adresser fortfarande."
  val doRename      = "Byt namn"
  def moved(by: String, from: Path, to: Path) = s"$by bytte namn på kanalen från ${from.name} till ${to.name}"
  val showLink      = "Visa länken"
  val closeLink     = "Stäng länken"
  val clientLink    = "Länk till en klient till"
  val clientLinkHow = s"Kopiera den, och klistra in den i webbläsaren där du vill använda snallo, till exempel i telefonen. Om du trycker på den i en chatt kan den öppnas inuti den appen i stället. Den fungerar en gång, inom ${Protocol.InviteDays} dagar. Ge den inte till någon annan: den som öppnar den kommer in som du."
  val copy   = "Kopiera"
  val copied = "Kopierad"
  val share  = "Dela"
  val close  = "Stäng"

  def notice(notice: Notice) = notice match
    case Notice.LinkNotUsed => "Du använder redan snallo i den här webbläsaren, så länken användes inte. Den fungerar fortfarande för den som ska ha den."
    case Notice.NotDone(Reason.NotAllowed) => "Det får du inte göra."
    case Notice.NotDone(Reason.PathTaken)  => "Det finns redan något med det namnet."
    case Notice.NotDone(Reason.TooManyQuestions) => "Du väntar redan på svar från många. Du kan fråga fler när några av dem har sagt ja."
    case Notice.NotDone(Reason.BadInvite)  => "Länken går inte att använda. Den är redan använd, stängd, för gammal eller inte fullständig."
    case Notice.NewClient                  => "Nu använder du snallo i en klient till. Om det inte var du som lade till den, säg till den som sköter snallo direkt: någon annan kan ha kommit in som du."
    case Notice.NoAnswer                   => "Anslutningen bröts innan det var klart. Försök igen när du är ansluten."
    case Notice.NotDone(_)                 => "Det gick inte."

  def tooLong(nbrOfCharacters: Int) = s"$nbrOfCharacters tecken för långt"
  val earlier      = "Visa tidigare snallar"
  val onlyForMe    = "Din egen kanal, för anteckningar och annat att komma ihåg. Bara du är medlem."
  def noSnalls(audience: Audience) = audience match
    case Audience.OnlyMe   => "Inga snallar än. Skriv den första, för att komma ihåg något! Spara inga lösenord här, för den som sköter servern skulle kunna läsa dem."
    case Audience.Members  => "Inga snallar än. En snall är ett meddelande på snallo. Skriv den första!"
    case Audience.Everyone => "Inga snallar än. Här kan du be om hjälp med snallo. Alla snallianer kan läsa och svara."
  val newSnalls    = "Nya snallar ↓"
  def writeSnall(audience: Audience) = audience match
    case Audience.OnlyMe   => "Snalla dig själv"
    case Audience.Members  => "Skriv en snall"
    case Audience.Everyone => "Snalla till alla"
  val send         = "Snalla"
  val sending      = "Skickar…"
  val waitsForConnection = "Skickas när du är ansluten"
  val notSent      = "Inte skickat"
  val remove       = "Ta bort"
  val changeSnall  = "Ändra eller kopiera din snall"
  val edit         = "Ändra"
  val edited       = "ändrad"
  val save         = "Spara"
  val delete       = "Ta bort"
  val deleteSnall  = "Ta bort din snall?"
  def deleteSnallHow(purgeAfterDays: Int) =
    val days = if purgeAfterDays == 1 then "1 dag" else s"$purgeAfterDays dagar"
    s"Andra ser att en snall är borttagen, men inte vad som stod. Du kan inte ångra det. Texten raderas från servern efter $days, och från backuperna inom ${purgeAfterDays + Protocol.MaxBackupDays} dagar."
  val deletedSnall = "Borttagen snall"
  val unknown      = "Okänd"

  val settings       = "Inställningar"
  val chooseLanguage = "Språk"
  def sameAsBrowser(language: String) = s"Samma som webbläsaren ($language)"

  val mail        = "Mejl"
  val mailHow     = "Med en mejladress kan du ta dig in igen om du blir av med alla dina klienter, till exempel om du tappar telefonen. Det är frivilligt. Andra snallianer kan inte se den, men den som sköter servern kan det. Den som kan läsa din mejl kan också komma in som du."
  val mailAddress = "Mejladress"
  val mailKnown   = "Om du blir av med alla dina klienter kan du få en länk hit med mejl."
  val removeMail  = "Ta bort adressen"
  val sendCode    = "Skicka en kod"
  def codeSent(address: String) = s"Vi har skickat en kod till $address. Skriv den här inom ${Protocol.MailCodeMinutes} minuter. Titta i skräpposten om den inte kommer."
  val mailCode    = "Kod"
  val confirm     = "Bekräfta"
  val cancel      = "Avbryt"
  def mailProblem(reason: Reason) = reason match
    case Reason.TooManyMails => "För många mejl har skickats. Försök igen i morgon."
    case _                   => "Koden är fel eller för gammal. Efter några försök behöver du en ny."
  def ownClients(nbrOfClients: Int, latest: String) = s"Du använder snallo i $nbrOfClients klienter. Den senaste lades till $latest."
  val wayBack     = "Har du använt snallo förut?"
  val wayBackHow  = "Om du har berättat din mejladress för snallo kan du få en länk som släpper in dig igen."
  val sendLink    = "Skicka en länk"
  def wayBackAsked(address: String) = s"Om en snallian har adressen $address är en länk på väg dit. Den fungerar en gång, inom ${Protocol.MailLinkMinutes} minuter. Titta i skräpposten om den inte kommer. Fråga annars den som sköter snallo."
  val wayBackImpossible = "snallo kan inte skicka mejl just nu. Be den som sköter snallo om en länk."
