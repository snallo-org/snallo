package snallo.server

import snallo.*

object RealEnv extends Env:
  def now(): Millis = Millis(System.currentTimeMillis())
  def newId(): String = Crypto.randomText(nbrOfBytes = 12)
  def newSecret(): String = Crypto.randomText(nbrOfBytes = 24)

/** What an admin can do by running a command on the server, while the server is stopped. */
class Admin(store: StateStore, env: Env):
  private val core = Core(env)

  /** The channel of the alpha release. */
  def createFamilyChannelIfMissing(): Unit =
    val state = store.load()
    if state.registry.channels.isEmpty then save(core.createChannel(state, "family")._2)

  /** An invitation for someone who will be an admin. */
  def inviteAdmin(name: String): Either[String, InviteCode] =
    if !Validate.isNameOk(name) then Left(s"This name cannot be used: $name")
    else Right(invite(InviteFor.NewMember(name, invitedBy = None)))

  /** An invitation for a new device, for example when the member has lost the only one. */
  def inviteDevice(nameOrId: String): Either[String, InviteCode] =
    val members = store.load().registry.members.values.toSeq
    members.filter(m => m.name == nameOrId || m.id.value == nameOrId) match
      case Seq(member) => Right(invite(InviteFor.NewDevice(member.id)))
      case Seq()       => Left(s"No member is called $nameOrId. Members: ${members.map(_.name).sorted.mkString(", ")}")
      case several     => Left(s"Several members are called $nameOrId. Use one of these: ${several.map(_.id.value).mkString(", ")}")

  private def invite(inviteFor: InviteFor): InviteCode =
    val (_, effects, code) = core.invite(store.load(), inviteFor)
    save(effects)
    code

  private def save(effects: Vector[Effect]): Unit =
    effects.foreach:
      case Effect.SaveChange(change) => store.save(change)
      case other                     => throw IllegalStateException(s"unexpected: $other")
