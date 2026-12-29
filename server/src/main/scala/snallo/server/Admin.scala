package snallo.server

import snallo.*

object RealEnv extends Env:
  export Crypto.{hash, isSigned}
  def now(): Millis = Millis(System.currentTimeMillis())
  def newId(): String = Crypto.randomText(nbrOfBytes = 12)
  def newSecret(): String = Crypto.randomText(nbrOfBytes = 24)

/** What an admin can do by running a command on the server, while the server is stopped. Left says what is wrong. */
class Admin(store: StateStore, env: Env):
  private val core = Core(env)

  /** What the server starts with. The channel of the alpha release is created the first time. */
  def loadWithFamilyChannel(): Either[String, State] =
    for state <- store.load() yield
      if state.registry.channels.nonEmpty then state
      else
        val (next, effects) = core.createChannel(state, "family")
        save(effects)
        next

  /** An invitation for someone who will be an admin. */
  def inviteAdmin(name: String): Either[String, InviteCode] =
    for
      _     <- Either.cond(Validate.isNameOk(name), (), s"This name cannot be used: $name")
      state <- store.load()
    yield invite(state, InviteFor.NewSnallian(name, invitedBy = None))

  /** An invitation for a new client, for example when the Snallian has lost the only one. */
  def inviteClient(nameOrId: String): Either[String, InviteCode] =
    for
      state    <- store.load()
      snallian <- find(nameOrId, state.registry.snallians.values.toSeq)
    yield invite(state, InviteFor.NewClient(snallian.id))

  private def find(nameOrId: String, snallians: Seq[Snallian]): Either[String, Snallian] =
    snallians.filter(m => m.name == nameOrId || m.id.value == nameOrId) match
      case Seq(snallian) => Right(snallian)
      case Seq()         => Left(s"No Snallian is called $nameOrId. There are: ${snallians.map(_.name).sorted.mkString(", ")}")
      case several       => Left(s"Several Snallians are called $nameOrId. Use one of these: ${several.map(_.id.value).mkString(", ")}")

  private def invite(state: State, inviteFor: InviteFor): InviteCode =
    val (_, effects, code) = core.invite(state, inviteFor)
    save(effects)
    code

  private def save(effects: Vector[Effect]): Unit =
    effects.foreach:
      case Effect.SaveChange(change) => store.save(change)
      case other                     => throw IllegalStateException(s"unexpected: $other")
