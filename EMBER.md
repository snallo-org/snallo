# EMBER: cold start for snallo

Written 2026-12-23. State and pointers; the facts are in the files pointed to.

**Freshness check:** the subject of the HEAD commit should start with `ember:` (`git log -1 --format=%s`). If not,
someone has committed since; read `git log` too.

## Read

1. [AGENTS.md](AGENTS.md): rules, arrangement of the code, and pitfalls.
2. [PROTOCOL.md](PROTOCOL.md), then `common/src/main/scala/snallo/Protocol.scala` and `model.scala`.
3. `server/src/main/scala/snallo/server/Core.scala`: the rules of the server.
4. The [roadmap](https://github.com/snallo-org/snallo-reqt/blob/main/prd/ROADMAP.md) in snallo-reqt: what alpha is.

## State

- `common/` is built and has been reviewed by the founder, except `InviteDevice` and `isSendIdOk`, which came later.
- `server/` is built and tested on localhost, and has not been reviewed by a human yet.
- There is no client.

## Next

1. The founder reviews `server/`.
2. `clients/core` (connection, key, state) and `clients/web` (Laminar, one responsive client). The server should then
   also be able to serve the web client on localhost.
3. A `Containerfile`, and then deployment.

## Not decided or not done

- Withdrawing a device that has been lost or stolen.
- A time limit for invitations, and a limit for the number of attempts and connections from one place.
- Protection against accidental renaming in `Change`, which is stored on disk.
- Characters and emojis: see `req/open` in snallo-reqt.
