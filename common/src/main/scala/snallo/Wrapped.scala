package snallo

import language.experimental.safe

/** A kind of text or number with a type of its own, so that a member cannot be mixed up with a channel. */
trait Wrapped[A]:
  opaque type Type = A
  def apply(value: A): Type = value
  extension (x: Type) def value: A = x

object MemberId extends Wrapped[String]
type MemberId = MemberId.Type

object DeviceId extends Wrapped[String]
type DeviceId = DeviceId.Type

object ChannelId extends Wrapped[String]
type ChannelId = ChannelId.Type

/** The secret part of an invitation link. */
object InviteCode extends Wrapped[String]
type InviteCode = InviteCode.Type

/** The public key of a device, in Base64. */
object PublicKey extends Wrapped[String]
type PublicKey = PublicKey.Type

/** Random text that a device signs to show that it has its key. It is new for each connection,
  * so that a copy of an old signature cannot be used to sign in.
  */
object Challenge extends Wrapped[String]
type Challenge = Challenge.Type

/** A signature of a challenge, in Base64. */
object Signature extends Wrapped[String]
type Signature = Signature.Type

/** Chosen by the client for each message it sends, so that sending again does not give a duplicate. */
object SendId extends Wrapped[String]
type SendId = SendId.Type

/** The number of an entry in an EventLog: 1, 2, 3 and so on. Each log has its own numbers. */
object EntryNr extends Wrapped[Long]
type EntryNr = EntryNr.Type

/** Milliseconds since 1970 in UTC, according to the clock of the server. */
object Millis extends Wrapped[Long]
type Millis = Millis.Type
