package snallo

import language.experimental.safe

/** The way to a place in the Snallo Tree, such as /snallian/alma/family. All names before the last one are branches.
  * The last one is a leaf, or one more branch.
  */
case class Path(names: Vector[String]):
  def /(name: String): Path = Path(names :+ name)

  def text: String = names.mkString("/", "/", "")

  def name: String = names.lastOption.getOrElse("")

  def branch: Path = Path(names.dropRight(1))

  /** Somewhere below the branch, and not the branch itself. */
  def isIn(branch: Path): Boolean = names.size > branch.names.size && names.startsWith(branch.names)

object Path:
  val MaxNameLength = 30
  private val MaxNbrOfNames = 10

  def apply(name: String): Path = Path(Vector(name))

  /** Only what looks the same everywhere in an address of a web browser. A hyphen last could be lost when a link is copied,
    * and one first could be mistaken for an option in a command. A userid cannot have hyphens at all, see UserId.
    */
  def isNameOk(name: String): Boolean =
    name.nonEmpty && name.length <= MaxNameLength && name.forall(isLetterOk) && !name.startsWith("-") && !name.endsWith("-")

  private def isLetterOk(c: Char): Boolean = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-'

  /** None if it is not a path. */
  def read(text: String): Option[Path] =
    val names = text.drop(1).split("/", -1).toVector
    Option.when(text.startsWith("/") && names.size <= MaxNbrOfNames && names.forall(isNameOk))(Path(names))

  /** The letters of a text that can be used in a name, such as "Åsas båt" to "asas_bat". It can be empty.
    * @param space what to write instead of a space
    */
  def nameFrom(text: String, space: String): String =
    val letters = text.trim.toLowerCase.flatMap: c =>
      if isLetterOk(c) then c.toString
      else if c.isWhitespace then space
      else similar.collectFirst { case (plain, letters) if letters.contains(c) => plain }.getOrElse("")
    val name = letters.dropWhile(_ == '-').take(MaxNameLength)
    name.take(name.lastIndexWhere(_ != '-') + 1)

  private val similar: Vector[(String, String)] = Vector(
    "a" -> "åäáàâãāăą", "c" -> "çćč", "d" -> "ðďđ", "e" -> "éèêëēęě", "g" -> "ğģ", "i" -> "íìîïīıį", "k" -> "ķ", "l" -> "łľļ",
    "n" -> "ñńňņ", "o" -> "öøóòôõōő", "r" -> "řŕ", "s" -> "śšşș", "t" -> "ťțţ", "u" -> "üúùûūůűų", "y" -> "ýÿ", "z" -> "źżž",
    "ae" -> "æ", "oe" -> "œ", "ss" -> "ß", "th" -> "þ",
  )

/** Who can see a leaf. */
enum Audience:
  case OnlyMe, Members, Everyone

/** How the Snallo Tree is arranged. The path tells who can see a leaf. */
object Tree:
  /** What belongs to each Snallian. Private: only members see a leaf here. */
  val Snallians: Path = Path("snallian")
  /** What everyone can read. Nothing is here yet. */
  val Open: Path = Path("open")
  /** For talking about snallo itself. All Snallians can read and write. */
  val Snallo: Path = Path("snallo")
  val Branches: Seq[Path] = Seq(Snallians, Open, Snallo)

  val Help: Path = Snallo / "help"

  private val Me = "me"

  /** The branch of each Snallian where the channels for direct messages are. */
  private val Direct = "dm"

  def home(userId: UserId): Path = Snallians / userId.value

  /** For notes to oneself. Nobody else can ever be invited. */
  def me(userId: UserId): Path = home(userId) / Me

  def isMe(path: Path): Boolean = path.branch.branch == Snallians && path.name == Me

  /** Where a Snallian finds the channel for direct messages with another. The other one finds the same channel at `fromOtherSide`. */
  def direct(self: UserId, other: UserId): Path = home(self) / Direct / other.value

  def isDirect(path: Path): Boolean = path.names match
    case Vector(top, _, Direct, _) => Path(top) == Snallians
    case _                         => false

  /** From /snallian/alma/dm/bo to /snallian/bo/dm/alma. */
  def fromOtherSide(path: Path): Path = path.names match
    case Vector(top, self, dm, other) => Path(Vector(top, other, dm, self))
    case _                            => path

  def audience(path: Path): Audience =
    if path.isIn(Snallo) then Audience.Everyone else if isMe(path) then Audience.OnlyMe else Audience.Members

  /** A top branch for a group, such as /friends, is given by those who run snallo. The rule is the same as for a userid, but it can
    * have hyphens.
    */
  def mayBeTopBranch(name: String): Boolean = Path.isNameOk(name) && !UserId.isReserved(name) && name != WebSocketName

  /** The clients connect to /ws, so it is not a place in the tree. */
  val WebSocketName = "ws"

  /** For now directly in one's own branch only, or in a top branch that one has been given. */
  def mayCreate(ownBranches: Seq[Path], path: Path): Boolean =
    ownBranches.contains(path.branch) && Path.isNameOk(path.name) && !isKeptFree(path)

  private def isKeptFree(path: Path): Boolean = path.branch.branch == Snallians && path.name == Direct
