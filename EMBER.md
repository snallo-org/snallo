# EMBER: cold start for snallo

Written 2026-12-23, in the evening. State and pointers; the facts are in the files pointed to.

**Freshness check:** the subject of the HEAD commit should start with `ember:` (`git log -1 --format=%s`). If not,
someone has committed since; read `git log` too.

## Read

1. [AGENTS.md](AGENTS.md): rules, arrangement of the code, and pitfalls. The rules about errors as values and about safe
   mode are recent decisions by the founder.
2. [PROTOCOL.md](PROTOCOL.md), then `Protocol.scala` and `model.scala` in `common/src/main/scala/snallo/`.
3. In `server/src/main/scala/snallo/server/`: `Core.scala` (all rules), then `SnalloServer.scala` (network, threads, state).
4. In [snallo-reqt](https://github.com/snallo-org/snallo-reqt), under `prd/`: `ROADMAP.md` for what alpha is, and
   `DESIGN.md`. Fetch both repos first.

## State

- `common/` and `server/` are built and have been reviewed by the founder. After that review: settings in `snallo.conf`,
  `AcceptInvite` can be sent again, the server hands out the web client, and fixes after a review by two agents.
- `clients/core/` and `clients/web/` are built, tested in Chrome on localhost, and reviewed by an agent. All findings of both
  reviews are fixed. The founder has not seen the client yet.
- Nothing is deployed. Nothing has been tried on a real phone.

## Next

1. The founder tries the web client, see README.md.
2. On a real iPhone, which we cannot test here: does the text box stay above the keyboard (`followKeyboard` in `Main.scala` of
   the web client), and is the key still there after some days? It needs HTTPS, so after deployment.
3. A `Containerfile`, and then deployment, together with the founder.

## Good to know for the client

- The key: ECDSA P-256 from Web Crypto, not extractable, kept in IndexedDB. What is signed, and how, is in PROTOCOL.md.
  Web Crypto only works over HTTPS or on localhost.
- The invitation code comes after `#invite=` in the address. Remove it from the address bar when it has been used.
- After `Failed` during sign-in the challenge is used up: send `Hello` again.
- A device that comes back asks with `ReadAfter` from the last number it has, until it has reached `lastNr`.
- The newest Laminar on Maven was a milestone (18.0.0-M5) on 2026-12-23. We use the newest stable version.
- `main.js` is 330 kB zipped. The Closure compiler makes it 190 kB, but Scala.js is about to drop the support for it.
- On an iPhone, a page on the home screen may have a storage of its own, and then it needs an invitation of its own.

## Not decided or not done

- The language of the web client. All texts are in English, in `Texts.scala`.
- Dialogs in the web client do not keep the keyboard focus inside.
- Withdrawing a device that has been lost or stolen.
- A time limit for invitations, and a limit for the number of attempts and connections from one place. Decide before the
  server can be reached from the internet.
- Protection against accidental renaming in `Change`, which is stored on disk.
- `Json.scala` is not in safe mode: the macro of uPickle 4.4.3 throws a `MatchError` there (`macros.scala:480`).
- Characters and emojis: see `req/open` in snallo-reqt.
