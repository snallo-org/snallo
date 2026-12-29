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

  /** What the server starts with. The channel where everyone can ask for help is created the first time. */
  def loadWithHelp(): Either[String, State] =
    for state <- store.load() yield
      if state.registry.leafAt(Tree.Help).isDefined then state
      else
        val (next, effects) = core.createForEveryone(state, Tree.Help)
        save(effects)
        next

  /** An invitation for someone who is not invited by a Snallian, such as the first one. */
  def inviteAdmin(name: String): Either[String, InviteCode] =
    for
      _     <- Either.cond(Validate.isNameOk(name), (), s"This name cannot be used: $name")
      state <- store.load()
    yield invite(state, InviteFor.Person(name, invitedBy = None, leaf = None))

  /** An invitation for a new client, for example when the Snallian has lost the only one. */
  def inviteClient(userId: String): Either[String, InviteCode] =
    for
      state    <- store.load()
      snallian <- find(UserId(userId), state.registry.snallians.values.toSeq)
    yield invite(state, InviteFor.NewClient(snallian.id))

  /** The Snallian gets a top branch, such as /friends, to create channels in. */
  def giveBranch(name: String, userId: String): Either[String, Path] =
    val branch = Path(name)
    for
      _     <- Either.cond(Tree.mayBeTopBranch(name), (), s"This name cannot be used: $name. Use a-z, 0-9 and _, and not a word that means something on snallo.")
      state <- store.load()
      _     <- Either.cond(!state.registry.topBranches.contains(branch), (), s"${branch.text} is already taken.")
      owner <- find(UserId(userId), state.registry.snallians.values.toSeq)
    yield
      val (_, effects) = core.giveTopBranch(state, branch, owner.id)
      save(effects)
      branch

  private def find(userId: UserId, snallians: Seq[Snallian]): Either[String, Snallian] =
    snallians.find(_.userId == userId)
      .toRight(s"No Snallian has the userid ${userId.value}. There are: ${snallians.map(_.userId.value).sorted.mkString(", ")}")

  private def invite(state: State, inviteFor: InviteFor): InviteCode =
    val (_, effects, code) = core.invite(state, inviteFor)
    save(effects)
    code

  private def save(effects: Vector[Effect]): Unit =
    effects.foreach:
      case Effect.SaveChange(change) => store.save(change)
      case other                     => throw IllegalStateException(s"unexpected: $other")
