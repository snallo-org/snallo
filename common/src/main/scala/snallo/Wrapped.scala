package snallo

import language.experimental.safe

/** A kind of text or number with a type of its own, so that a Snallian cannot be mixed up with a channel. */
trait Wrapped[A]:
  opaque type Type = A
  def apply(value: A): Type = value
  extension (x: Type) def value: A = x

object SnallianId extends Wrapped[String]
type SnallianId = SnallianId.Type

/** The name that a Snallian chooses once, which is a part of paths. Two Snallians never have the same. */
object UserId extends Wrapped[String]:
  private val MinLength = 2

  /** Could be mistaken for snallo itself, or for something in the tree. */
  private val Reserved = Set(
    "admin", "administrator", "board", "doctor", "guest", "help", "me", "member", "moderator", "official", "open", "owner", "root", "security",
    "snallian", "snallo", "snallorator", "snallord", "support", "system", "webmaster",
  )

  def isOk(userId: UserId): Boolean =
    Path.isNameOk(userId.value) && userId.value.length >= MinLength && !Reserved(userId.value)

  /** Such as bjornregnell for Björn Regnell. None if the name has too few letters that can be used. */
  def from(name: String): Option[UserId] =
    Some(Path.nameFrom(name, space = "")).filter(_.length >= MinLength).map(UserId(_))

  /** The same if it is free, and otherwise with the lowest number that makes it free, starting with 2.
    * @param wanted only has letters that can be used
    */
  def firstFree(wanted: UserId, isTaken: UserId => Boolean): UserId =
    def firstFrom(candidate: UserId, nextNr: Int): UserId =
      if isOk(candidate) && !isTaken(candidate) then candidate
      else firstFrom(UserId(wanted.value.take(Path.MaxNameLength - nextNr.toString.length) + nextNr), nextNr + 1)
    firstFrom(wanted, nextNr = 2)

type UserId = UserId.Type

object ClientId extends Wrapped[String]
type ClientId = ClientId.Type

object ChannelId extends Wrapped[String]
type ChannelId = ChannelId.Type

/** The secret part of an invitation link. */
object InviteCode extends Wrapped[String]
type InviteCode = InviteCode.Type

/** The public key of a client, in Base64. */
object PublicKey extends Wrapped[String]
type PublicKey = PublicKey.Type

/** Random text that a client signs to show that it has its key. It is new for each connection,
  * so that a copy of an old signature cannot be used to sign in.
  */
object Challenge extends Wrapped[String]
type Challenge = Challenge.Type

/** A signature of a challenge, in Base64. */
object Signature extends Wrapped[String]
type Signature = Signature.Type

/** Chosen by the client for each snall it sends, so that sending again does not give a duplicate. */
object SendId extends Wrapped[String]
type SendId = SendId.Type

/** The number of an entry in an EventLog: 1, 2, 3 and so on. Each log has its own numbers. */
object EntryNr extends Wrapped[Long]
type EntryNr = EntryNr.Type

/** Milliseconds since 1970 in UTC, according to the clock of the server. */
object Millis extends Wrapped[Long]
type Millis = Millis.Type
