# EMBER: cold start for snallo

Written again from the beginning on 2027-01-01, and checked against the code and snallo-reqt. State and pointers; the facts are in the files pointed to.

**Freshness check:** the subject of the HEAD commit should start with `ember:` (`git log -1 --format=%s`). If not,
someone has committed since; read `git log` too.

## Read

1. [AGENTS.md](AGENTS.md): rules, arrangement of the code, how to run the tests quickly, and pitfalls. The rules about errors as values and about safe
   mode are decisions by the founder.
2. [PROTOCOL.md](PROTOCOL.md), then `Protocol.scala` and `model.scala` in `common/src/main/scala/snallo/`.
3. In `server/src/main/scala/snallo/server/`: `Core.scala` (all rules), then `SnalloServer.scala` (network, threads, state).
4. In [snallo-reqt](https://github.com/snallo-org/snallo-reqt), under `prd/`: `ROADMAP.md` for what to build and in which order, `DONE.md` for what
   is built, and `DESIGN.md`. Bugs are in `bug/`, and questions and proposals in `req/`. Fetch both repos first.

## State

- **v0.2.6 (e286d4b) runs at `app.snallo.org` since 2027-01-01**, with protocol version 4. Nothing is built that is not deployed. How it is deployed is not in this repo.
- There is real data since 2026-12-29, from real users, so what is stored has to be readable by the next version.
- What it can do: channels with members, `/snallo/help`, top branches, links for one person or a group, direct messages, mail address and a way back in by mail, unread
  snalls, editing and deleting, and settings in English and Swedish. See `DONE.md` in snallo-reqt, and PROTOCOL.md for how each of them works.
- The text of what is edited or deleted is purged after 30 days, since v0.2.5. The first snalls were deleted on 2026-12-31, so nothing is purged before 2027-01-30.
  The client also says that it is gone from the backups within 90 days. That is not true yet: `backupsExpire` in snallo-reqt, made outside this repo, has to be ready by 2027-03-31.
- Going back from v0.2.6 to an earlier v0.2 should work, since the files have the same format, but it is not tried with real data. A version that cannot read edited or
  deleted snalls (2c14a2a or earlier) cannot be used.
- Tried by the founder on an iPhone with v0.2.6 or v0.2.5: the page loads itself again when there is a new version, editing a snall and writing in a channel with the
  keyboard open, and dragging in low and high boxes.

## Next

The founder has decided the order. Deploy only after a yes from the founder.

1. **Build `changeUserId`, `configureUserIdChange` and `changeName`.** How is decided: read `req/closed/req-20270101-2137-changeUserId.md` in snallo-reqt, and these features in
   `FEATURES.md`. It changes the protocol (version 5) and what is stored, and there is no way back to v0.2.6 when someone has used it. Also correct `userIdHow` in
   `i18n.scala` and Userid under "Words" in AGENTS.md, which say that it cannot be changed. Nothing is built yet. It is deployed by itself, before the rest of v0.3.
2. **Then the page for joining**, which is the rest of v0.3: `simpleJoin`, `confirmAge`, `avoidDoubleAccounts` and `warnInsideApp`.
3. The version after that is v0.4, see `ROADMAP.md`.

Waits for the founder:

- To look at the Swedish texts in `i18n.scala`, one part at a time when it is changed, and first the page for joining.
- To try in the deployed version: changing the name of a channel, and closing a direct channel. Writing a mail address on an iPhone waits until v0.4.
- To see if the key is still there on an iPhone after some days.

Look out for: the client did not react for a while on an iPhone, just after v0.2.5 was deployed. Seen once, and not explained. See
`bug/open/bug-20270101-2115-hangsAfterNewVersion.md` in snallo-reqt.

Wait until snalls can be flagged (`flagSnall`), decided by the founder: open channels such as `/open/userid/snalls`, and pictures.

## Good to know

- Version: raise the last number in `build.sbt` for corrections and the middle one for something new. Tag what is deployed, such as `v0.2.6`. `Build.Id` is the version and the commit.
- The key: ECDSA P-256 from Web Crypto, not extractable, kept in IndexedDB. What is signed, and how, is in PROTOCOL.md.
  Web Crypto only works over HTTPS or on localhost.
- The invitation code comes after `#invite=` in the address. Remove it from the address bar when it has been used.
- A link that is opened inside a chat app may end up in the web browser of that app, which has a storage of its own. So the page for a link starts with how to copy it, and
  the first page has a place to paste it (`InviteLink.scala`). Not tried in such an app yet.
- On an iPhone, a page on the home screen may have a storage of its own, or open in another browser. Then it needs a link
  of its own, from Add client.
- Scrolling by touch, and the keyboard, work in a special way on an iPhone, and the tests in Chrome can only imitate it. See `followKeyboard` and `isWriting` in `Main.scala` of the
  web client, and `isInScrollable` in `Dialog.scala`. A change there has to be tried on a real iPhone.
- `main.js` is 436 kB zipped (v0.2.6), built with `fullLinkJS`. An earlier version was 330 kB, and 190 kB with the Closure compiler. The founder decided on 2027-01-01 not to
  use Closure, since Scala.js is about to drop the support for it. We use the newest stable version of Laminar, which was not the newest one on Maven on 2026-12-23.

## Not decided or not done

- Withdrawing a client that has been lost or stolen.
- A channel cannot be moved to another branch or deleted, and a member cannot leave or be removed.
- Notifications when snallo is not open.
- Help for putting snallo on the home screen, see `homeScreenHelp`. An iPhone never lets a page ask.
- A limit for the number of connections in total. There is one for each address.
- Protection against accidental renaming in `Change`, which is stored on disk.
- The file `bookmarks.jsonl` keeps every move of a bookmark, although only the last one for each leaf is needed.
- Dialogs in the web client do not keep the keyboard focus inside.
- `Json.scala` is not in safe mode: the macro of uPickle 4.4.3 throws a `MatchError` there (`macros.scala:480`).
- The licenses of the libraries should be handed out together with the program and `main.js`.
- A visual language, and a better logo and icon.
