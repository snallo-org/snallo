# EMBER: cold start for snallo

Written 2027-01-01. State and pointers; the facts are in the files pointed to.

**Freshness check:** the subject of the HEAD commit should start with `ember:` (`git log -1 --format=%s`). If not,
someone has committed since; read `git log` too.

## Read

1. [AGENTS.md](AGENTS.md): rules, arrangement of the code, and pitfalls. The rules about errors as values and about safe
   mode are decisions by the founder.
2. [PROTOCOL.md](PROTOCOL.md), then `Protocol.scala` and `model.scala` in `common/src/main/scala/snallo/`.
3. In `server/src/main/scala/snallo/server/`: `Core.scala` (all rules), then `SnalloServer.scala` (network, threads, state).
4. In [snallo-reqt](https://github.com/snallo-org/snallo-reqt), under `prd/`: `ROADMAP.md` for what to build and in which order, and
   `DESIGN.md`. Fetch both repos first.

## State

- Alpha is built: `common/`, `server/`, `clients/core/` and `clients/web/`. The founder has reviewed `common/` and `server/`,
  and has tried the web client on localhost, where everything worked. The findings of the agents' reviews are fixed.
- Limits for strangers are in place: invitations work for 7 days, and there is a limit for connections and for failed
  attempts from each address. See PROTOCOL.md and `snallo.conf.example`.
- There is a `Containerfile`, see README.md.
- After that: English and Swedish, and a gear at the top right with settings, where the user chooses language. Built 2026-12-29. The founder has not looked at the Swedish texts yet.
- The server can send mail (`Mailer.scala`, settings `mail.*`, command `try-mail`). Tried on 2026-12-29 with a real mail provider: it
  arrived in the inbox at two other providers.
- A Snallian can give a mail address in the settings, which is not required, and get a link by mail after having lost all clients. See "Mail
  address" in PROTOCOL.md. The other clients are told when one is added. Deployed 2026-12-29, and tried by the founder with
  real mail: both the code and the link worked. Without `mail.*` in the settings it is hidden.
- A link that is opened inside a chat app, such as Discord on an iPhone, may end up in the web browser of that app, which has a storage of its own. So
  the page for a link starts with how to copy it, and the first page has a place to paste it (`InviteLink.scala`). Not tried in such an app yet.
- The code uses the words in the table at [snallo.org](https://snallo.org/#words) since 2026-12-29, see "Words" in AGENTS.md.
- The first part of the Snallo Tree is built: a new Snallian chooses a name and a userid and
  gets `/snallian/userid/me` for notes, creates private channels and invites to them, and everyone can ask in `/snallo/help`.
  See "The Snallo Tree" and "New to snallo" in PROTOCOL.md.
- An owner can make one link that many can use to join a channel (`InviteFor.Group`), see it again, see how many have joined, and close it. The commands
  `give-branch`, `move-branch`, `take-branch` and `list-branches` are for top branches, such as `/friends`. 
- Scala 3.10.1 since 2026-12-29.
- A dot and a number show unread snalls in other channels, see "Unread" in PROTOCOL.md.
- When joining, it says that the idea is to use real names. Decided by the founder on 2026-12-29.
- Two Snallians can snall each other directly, in one leaf with a path for each of them (`Tree.direct`, `Leaf.seenBy`). See "Direct
  messages" in PROTOCOL.md. Deployed 2026-12-30. Either of them can close the channel (`CloseDirect`, `Leaf.closedBy`).
  It is explained for users at [snallo.org](https://snallo.org/#direct).
- The owner of a channel can change its name (`RenameLeaf`). Earlier paths still lead to it. This is protocol version 3: a client
  with version 2 is told to load the page again. Deployed 2026-12-30.
- Channels and top branches can have `-` in their names since 2026-12-30, but a userid cannot. A client that was opened before
  that version does not understand such a path, and has to be reloaded.
- Snallians can edit, delete and copy their own snalls, from a menu in the snall (`SnallMenu.scala`, `EditSnall`, `DeleteSnall`). See "Editing and
  deleting" in PROTOCOL.md. This is protocol version 4. Deployed 2026-12-31, and tried by the founder
  on a computer. There is no way back to 2c14a2a, which cannot read the file of a leaf where a snall has been edited or deleted.
- **`purgeDeleted` is built (v0.2.5, ccfe35e) but not deployed. It has to be in use by 2027-01-30**, 30 days after the first day when snalls could be
  deleted, since the client says that the text is removed after 30 days. See `EventLog.purged`, `StateStore.purge`, the setting `purge.afterDays`, and "Editing and
  deleting" in PROTOCOL.md. The format of the files is the same, so it should be possible to go back to v0.2.4, but that is not tried.
  The client also says that it is gone from the backups within 90 days, and that depends on `backupsExpire`, which is not done.
- The version of snallo is in `build.sbt`, and `Build.Id` is that and the commit, such as `v0.2.0-a3bc3ba`. The client shows it, and loads itself again when the
  server has another build (`LoadAgain`, `loadAgain` in `Main.scala`). Deployed 2026-12-31. The loading
  worked on the computer of the founder when v0.2.1 was deployed, and an iPhone showed v0.2.2 without anyone loading the page again. Clients that are older than this have to be loaded again by hand
  the first time. Raise the last number for corrections and the middle one for something new, and tag what is deployed, such as `v0.2.0`.
- **v0.2.4 (a541891) runs at `app.snallo.org` since 2027-01-01**, with all of the above. New since v0.2.3: boxes follow `offsetTop` of `visualViewport`, so that editing a
  snall is above the keyboard. Tried on an iPhone by the founder, also writing in a channel. There is real data since 2026-12-29, so what is stored has to be readable by the next version.
  How it is deployed is not in this repo.
- New in v0.2.1: the field for the userid can be emptied (`JoinForm.scala`), a text that is always at the top of one's own channel, and a link from the
  page for joining to what snallo does with personal data. v0.2.2 only has a shorter text in one's own channel, chosen by the founder. The protocol and
  what is stored are the same as in v0.2.0.

## Next

The requirements were checked against v0.2.0 on 2027-01-01, and what the first testers said is written there. The founder has decided the
order, see `ROADMAP.md` in snallo-reqt. Deploy only after a yes from the founder.

0. **Deploy v0.2.5** when the founder says yes, before the rest of v0.3. It also has a correction for `bug/open/bug-20270101-2020-settingsShake.md` in snallo-reqt:
   a box only follows `visualViewport` when the user is writing (`isWriting` in `Main.scala` of the web client). Only tried in Chrome. On an iPhone: drag in the
   settings, and also edit a snall, write in a channel and write a mail address, which should work as before.
   At that deploy, see if an iPhone loads the page only once. v0.2.4 corrects `bug/open/bug-20270101-1900-loadsManyTimes.md` in snallo-reqt (`loadWhenReady` in `Main.scala`
   of the web client), and shows the field where the user writes when a box is higher than what is visible above the keyboard (`showField`).
   It is the old client that loads the page, so the correction is not tried yet. When v0.2.4 was deployed it was loaded once, by v0.2.3. Move the bug to `bug/closed` if it works.
1. **The rest of v0.3**: `simpleJoin`, `confirmAge`, `avoidDoubleAccounts`, `warnInsideApp` and `changeUserId`. The text in `simpleJoin` that a userid
   can be changed later is only true together with `changeUserId`, which changes both the protocol and what is stored, so show the founder a proposal first.
   The shorter backups (`backupsExpire`) are made outside this repo.
2. The founder looks at the Swedish texts in `i18n.scala`, one part at a time when it is changed, and first the page for joining. New in v0.2.1:
   `useSuggestion`, `personalData` and the first one in `noSnalls`.
3. Not yet tried in the deployed version: changing the name of a channel, and closing a direct channel. On a real iPhone: is the key still
   there after some days?
4. Decided by the founder for v0.4: `severalMailAddresses`, at most 3, and one that is not confirmed is saved but removed after 30 days.

Later: `/open/userid/snalls` and other open channels wait until snalls can be flagged, and so do pictures. Decided by the founder on 2027-01-01.

## Good to know for the client

- The key: ECDSA P-256 from Web Crypto, not extractable, kept in IndexedDB. What is signed, and how, is in PROTOCOL.md.
  Web Crypto only works over HTTPS or on localhost.
- The invitation code comes after `#invite=` in the address. Remove it from the address bar when it has been used.
- After `Failed` during sign-in the challenge is used up: send `Hello` again.
- A client that comes back asks with `ReadAfter` from the last number it has, until it has reached `lastNr`.
- The newest Laminar on Maven was a milestone (18.0.0-M5) on 2026-12-23. We use the newest stable version.
- `main.js` is 330 kB zipped. The Closure compiler makes it 190 kB, but Scala.js is about to drop the support for it.
- On an iPhone, a page on the home screen may have a storage of its own, or open in another browser. Then it needs a link
  of its own, from Add client.

## Not decided or not done

- Notifications when snallo is not open, and marking a snall as unread.
- The file `bookmarks.jsonl` keeps every move of a bookmark, although only the last one for each leaf is needed.
- A channel cannot be moved to another branch or deleted, and a member cannot leave or be removed.
- Undoing a deletion, and seeing earlier versions of a snall, see `undoDelete` and `earlierVersions` in snallo-reqt.
- Help under the gear for putting snallo on the home screen, with advice for the web browser that is used. An iPhone never lets a page ask.
- A visual language, and a better logo and icon.
- Dialogs in the web client do not keep the keyboard focus inside.
- Withdrawing a client that has been lost or stolen.
- A limit for the number of connections in total. There is one for each address.
- Protection against accidental renaming in `Change`, which is stored on disk.
- `Json.scala` is not in safe mode: the macro of uPickle 4.4.3 throws a `MatchError` there (`macros.scala:480`).
- The licenses of the libraries should be handed out together with the program and `main.js`.
- Characters and emojis: see `req/open` in snallo-reqt.
