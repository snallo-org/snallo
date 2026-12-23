package snallo

/** A kind of text or number with a type of its own, so that a member cannot be mixed up with a channel. */
trait Wrapper[A]:
  opaque type Type = A
  def apply(value: A): Type = value
  extension (x: Type) def value: A = x

object MemberId extends Wrapper[String]
type MemberId = MemberId.Type

object DeviceId extends Wrapper[String]
type DeviceId = DeviceId.Type

object ChannelId extends Wrapper[String]
type ChannelId = ChannelId.Type

/** The secret part of an invitation link. */
object InviteCode extends Wrapper[String]
type InviteCode = InviteCode.Type

/** The public key of a device, in Base64. */
object PublicKey extends Wrapper[String]
type PublicKey = PublicKey.Type

/** Random text that a device signs to show that it has its key. */
object Challenge extends Wrapper[String]
type Challenge = Challenge.Type

/** A signature of a challenge, in Base64. */
object Signature extends Wrapper[String]
type Signature = Signature.Type

/** Chosen by the client for each message it sends, so that sending again does not give a duplicate. */
object SendId extends Wrapper[String]
type SendId = SendId.Type

/** The number of an entry in a channel: 1, 2, 3 and so on. */
object EntryNr extends Wrapper[Long]
type EntryNr = EntryNr.Type

/** Milliseconds since 1970 in UTC, according to the clock of the server. */
object Millis extends Wrapper[Long]
type Millis = Millis.Type
