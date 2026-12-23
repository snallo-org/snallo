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

- `common/` and `server/` are built, tested on localhost and reviewed by the founder.
- The server reads its settings from environment variables, listed when it is run with `help`.
- There is no client, and nothing is deployed.

## Next

In this order, with a commit and a push after every part that works:

1. **Configuration file** instead of environment variables: `configFile`, `configureServer` and `safeConfiguration` in
   snallo-reqt. Only the `server.` settings are needed in alpha. `messages.keepDeletedDays` belongs to beta.
2. **`clients/core`**: connection, reconnection, key, sending again, and state. The rules as pure functions in safe mode,
   tested on Node.js.
3. **The server hands out the web client**, so that the page and the WebSocket have the same origin.
4. **`clients/web`**: Laminar, one responsive page. Open an invitation link, read, write, see who and when, invite.
5. **A test in a real web browser**: two members chat, the server is restarted, and the history is still there.
6. **Review with fresh eyes**, by agents that get the code and the requirements but no conclusions. Check every finding.
7. A `Containerfile`, and then deployment, together with the founder.

## Good to know for the client

- The key: ECDSA P-256 from Web Crypto, not extractable, kept in IndexedDB. What is signed, and how, is in PROTOCOL.md.
  Web Crypto only works over HTTPS or on localhost.
- The invitation code comes after `#invite=` in the address. Remove it from the address bar when it has been used.
- After `Failed` during sign-in the challenge is used up: send `Hello` again.
- A device that comes back asks with `ReadAfter` from the last number it has, until it has reached `lastNr`.
- The newest Laminar on Maven was a milestone (18.0.0-M5) on 2026-12-23. Choose the newest stable version.
- Node.js 22 has a WebSocket client built in, so Chrome without a window can be controlled over its debugging protocol
  without more dependencies. Always use a temporary profile.

## Not decided or not done

- Withdrawing a device that has been lost or stolen.
- A time limit for invitations, and a limit for the number of attempts and connections from one place. Decide before the
  server can be reached from the internet.
- Protection against accidental renaming in `Change`, which is stored on disk.
- `Json.scala` is not in safe mode: the macro of uPickle 4.4.3 throws a `MatchError` there (`macros.scala:480`).
- Characters and emojis: see `req/open` in snallo-reqt.
