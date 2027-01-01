package snallo.web

import snallo.*
import snallo.client.{ClientState, Input}
import com.raquo.laminar.api.L.{Input as _, *}

/** Where someone who is new to snallo chooses a name and a userid. */
class JoinForm(state: Signal[ClientState], texts: Texts, tell: Input => Unit):
  private val name = Var("")
  /** What the person has written as userid, which can be empty. None as long as the userid follows the name. */
  private val typed = Var(Option.empty[String])
  private val isPressed = Var(false)

  private val wanted: Signal[Option[UserId]] = name.signal.combineWith(typed.signal).map: (name, typed) =>
    UserId.from(typed.getOrElse(name))
  .distinct

  /** What the server has said about the one that is wanted now. */
  private val checked = wanted.combineWith(state.map(_.checkedUserId)).map((wanted, checked) => checked.filter(c => wanted.contains(c.userId))).distinct

  /** A suggestion replaces what comes from the name, but not what the person has typed. */
  private val chosen: Signal[Option[UserId]] = checked.combineWith(typed.signal).map: (checked, typed) =>
    checked.filter(c => c.isFree || typed.isEmpty).map(_.suggestion)
  .distinct

  private val profile: Signal[Option[Profile]] = chosen.combineWith(name.signal).map: (userId, name) =>
    userId.filter(_ => Validate.isNameOk(name.trim)).map(Profile(_, name.trim))

  /** The person has written a userid, but could have one that comes from the name instead. */
  private val canFollow: Signal[Boolean] = name.signal.combineWith(typed.signal).map: (name, typed) =>
    typed.isDefined && UserId.from(name).exists(suggestion => !typed.map(UserId.lettersFrom).contains(suggestion.value))
  .distinct

  val element: HtmlElement = form(
    cls := "join",
    label(
      span(texts.yourName),
      input(
        nameAttr := "name",
        autoComplete := "name",
        maxLength := Protocol.MaxNameLength,
        placeholder := texts.firstAndLastName,
        controlled(value <-- name, onInput.mapToValue --> name),
      ),
    ),
    label(
      span(texts.userId),
      input(
        nameAttr := "userid",
        autoComplete := "off",
        autoCapitalize := "none",
        spellCheck := false,
        maxLength := Path.MaxNameLength,
        // One that is too short is still shown as it is.
        controlled(
          value <-- chosen.combineWith(typed.signal, wanted).map: (chosen, typed, wanted) =>
            typed.fold(chosen.orElse(wanted).fold("")(_.value))(UserId.lettersFrom),
          onInput.mapToValue.map(Some(_)) --> typed,
        ),
      ),
    ),
    div(
      cls := "muted", role := "status",
      child <-- checked.combineWith(chosen).map:
        case (Some(c), None) => span(
          texts.userIdTaken(c.userId.value), " ",
          button(cls := "suggestion", tpe := "button", c.suggestion.value, onClick --> (_ => typed.set(Some(c.suggestion.value)))),
        )
        case (_, Some(userId)) => span(texts.userIdFree(userId.value))
        case _                 => span(texts.userIdLetters)
    ),
    child.maybe <-- canFollow.map(Option.when(_)(
      button(cls := "follow", tpe := "button", texts.useSuggestion, onClick --> (_ => typed.set(None)))
    )),
    p(cls := "muted", texts.userIdHow),
    button(
      cls := "main", tpe := "submit", texts.join,
      disabled <-- profile.combineWith(isPressed.signal).map((profile, pressed) => profile.isEmpty || pressed),
    ),
    onSubmit.preventDefault.compose(_.withCurrentValueOf(profile)) --> { (_, profile) =>
      if profile.isDefined && !isPressed.now() then
        isPressed.set(true)
        tell(Input.Join(profile))
    },
    wanted.changes.debounce(200) --> (_.foreach(userId => tell(Input.CheckUserId(userId)))),
    // Someone else was quicker with the same userid, so the person has to choose again.
    onMountCallback: context =>
      for old <- state.map(_.profile).observe(using context.owner).now() do
        name.set(old.name)
        typed.set(Some(old.userId.value))
        tell(Input.CheckUserId(old.userId)),
  )
