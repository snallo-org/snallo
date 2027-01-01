# AGENTS.md: snallo

Instructions for agents, whichever model they run. Cold start: read [EMBER.md](EMBER.md), then this file.

## Rules

- This repo is public. No secrets, no invitation links, no private information.
- Everything is written in English, in a simple and direct style. Names say what things are.
- Code comes only from maintainers and the agents they use. The maintainer who sends it is responsible for it.
- Requirements are in [snallo-reqt](https://github.com/snallo-org/snallo-reqt). If something turns out to be missing
  there while you build, add it there too. Test names start with the name of the requirement they concern.
- Commit messages have no lines that credit an AI. Never force-push.
- `sbt test` has to pass before a push.

## How the code is arranged

- `common/`: data and pure functions only. No threads, files, network or `java.time`, since it also runs in web browsers.
  `model.scala` and `Protocol.scala` are written to be read by humans, without annotations.
- `server/`: `Core` has all rules and is pure, given an `Env` with time and randomness. `SnalloServer` performs the effects
  that the core asks for. One thread owns the state: do not touch the state or the files from any other thread.
- `clients/core/`: `ClientCore` has all rules of a client and is pure, in the same way as `Core` in the server: a state and
  an input give a new state and effects. `ClientRunner` performs the effects. Time comes in as a parameter.
- `clients/web/`: shows a `ClientState` with Laminar, and turns what the user does into `Input`. No rules here. All texts are
  in `i18n.scala`, once for each language: a new text has to be written in all of them, or it does not compile. The build copies the web client into the program of the server, which hands it out from memory.
- Names of Scala files: a capital first letter when the file has a type or object with that name, which is the most
  important one in the file (`Core.scala`). A small first letter when the file collects several that are equally
  important (`model.scala`). Never a hyphen, since file names can end up in the names of generated classes.
- Files with `import language.experimental.safe` are checked by the compiler: no input or output, no global mutable state
  and no casts. All of `common/` except `Json`, `Registry` and `Core` in the server, and all of `clients/core/` except
  `ClientRunner` and `ClientKey`, and `i18n.scala` in the web client, are such files. Do not remove
  the import, and do not get around it with `@assumeSafe`, unless the maintainer has said yes. New files with only data
  and rules should have it too. It does not notice exceptions or `scala.util.Random`: avoid those yourself.
  What `Core` needs from the outside comes through `Env`.
- Save first, then tell. If saving fails, the server stops, since the state in memory may differ from the disk.
- If the caller can do something about an error, return it as a value: `Option`, or `Either` with what is wrong to the left.
  Otherwise throw an exception. `CannotSave` is an exception so that nobody can forget to look at it.
- Catch specific exceptions, close to where they are thrown. Do not use `Try`, since it also hides bugs. The only place that
  catches everything is the loop of the owner thread in `SnalloServer`: it disconnects the client and goes on.
- Never write what Snallians have written to the log. Use `Problem.describe`.

## Words

The table at [snallo.org](https://snallo.org/#words) is for users, and the code uses the same words:

- `Snallian`: someone who uses snallo. A **member** is a Snallian who takes part in a channel, so use that word only about channels.
- `Client`: a place where a Snallian uses snallo, with a key of its own, such as one web browser. Not a computer or a phone.
- **Leaf**: a place in the Snallo Tree where something is written. A channel is the only `LeafType` so far. Say leaf in rules that hold for
  all types, and never node, since that is something else in JavaScript. A **branch** has leaves, such as `/snallian/alma`.
  A **top branch**, such as `/friends`, is given to a Snallian by those who run snallo.
- `Bookmark`: how far a Snallian has read in a leaf. What comes after it is **unread**. A snall is read when it is shown in the window that the user is using. Never tell others where it is.
- `Path`: where a leaf is. `Tree` has the rules for what a path means, such as who can see what is there. A leaf is referred to by its
  `LeafId` and not by its path, since a channel can get another name, and a direct channel has one path for each of the two.
- **Userid**: unique, part of paths, and never changed or used again. The name of a Snallian is what others see, and need not be unique.
- **Snall**: what someone has written in a channel. A **message** is what clients and servers send to each other, see `Protocol.scala`.

## Good to know

- We use the newest stable Scala (Scala Next, not LTS), as decided by the founder. Bugs in it are reported to the Scala community.
- `sbt --client` keeps sbt running and makes each command faster. If `build.sbt` has an error, a `reload` waits for an answer
  for ever: use `</dev/null` and `timeout`.
- To run the tests of the server faster, compile with `sbt --client "server/Test/compile; server/copyResources"`, get the class path with
  `sbt --client "export server/Test/fullClasspath"`, and run the suites at the same time, in the directory `server`:
  `java --sun-misc-unsafe-memory-access=allow -cp <class path> org.junit.runner.JUnitCore snallo.server.CoreSuite`. `WebClientSuite` is the
  slowest, so give it a process of its own. If a server cannot bind its port, two suites chose the same one: run that suite again.
- `sbt "commonJVM/test; commonJS/test; clientCore/test; clientWeb/test"` stops at the first project with a failure.
- Look at the pictures in `server/target/pictures` after a change to the web client. Tests do not see if it is ugly.
- In a class with a parameter named `language`, `import language.x` does not compile: Scala takes it for a language import.
- Chrome without a window has no pointing device, so `(pointer: fine)` is false there.
- Snallians may have the client open while the server gets a new version, so an old client can meet a new server.
  The web client then loads itself again, see `LoadAgain`. It waits while a `.box` or `.join` is shown: anything else where writing would be lost has to be added to `isFillingInForm`.

- uPickle: use `ReadWriter.derived`. `macroRW` does not work for our enums.
- uPickle reads a JSON `null` as a Scala `null` for any type. `Json.decode` refuses that, so always use it for data from
  outside.
- An enum case without parameters is written as a plain string. Give each protocol message at least one field.
- Renaming a case or a field changes the protocol and the files on disk. The tests compare with the examples in
  `PROTOCOL.md`, but there is no such protection yet for `Change` in `Registry.scala`.
- Jetty does not throw when a closed connection is used. The callback is told instead.
- Jetty: a listener has to ask for each message with `demand`. We do that after a message is handled, so a client cannot
  fill the queue.
- `Mailer` waits for the mail server, up to 20 seconds for each answer. Never call it in the owner thread: `MailQueue` does it. What it returns can
  contain a mail address, so it must not go to the log. The tests have a mail server of their own, and never send real mail.
- `AskForMailLink` must get the same answer, and as quickly, whether the address is known or not. That is why the links are made in a step of
  its own (`Effect.MakeMailLinks`).
- Mail addresses are in `mails.jsonl`, which is replaced each time, unlike the logs: an address that is removed must be gone.
- Logs are only added to, with one exception: `StateStore.purge` replaces the file of a leaf with one where old texts are gone. The rule is
  `EventLog.purged`, and the log in memory must be the same before and after. So a new event or field that has a text from a Snallian,
  and that can be changed or deleted, has to be handled there too.
- When searching and replacing, use `git grep`, so that `target/` is left alone.
- A JVM that is stopped with SIGTERM exits with 143. That is a normal stop.
