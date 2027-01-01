# snallo protocol

**Status: version 4 (2026-12-31).** The messages are defined in
[`Protocol.scala`](common/src/main/scala/snallo/Protocol.scala) and
[`model.scala`](common/src/main/scala/snallo/model.scala).

This is how a snallo client talks to the server. The requirements are in
[snallo-reqt](https://github.com/snallo-org/snallo-reqt).

## Transport

- The client opens a WebSocket to `wss://app.snallo.org/ws`.
- Every message is one text frame with one JSON object. The field `type` says which message it is.
- Unknown fields are ignored. A client ignores a message with an unknown `type`. The server answers it with
  `Failed`.

## Client to server (`ToServer`)

| `type` | Fields | Meaning |
|---|---|---|
| `Hello` | `version` | First message. The protocol version of the client. |
| `LookAtInvite` | `code` | Ask what an invitation is for, without using it. |
| `CheckUserId` | `code`, `userId` | Ask if a userid is free. Only for someone with an invitation. |
| `AcceptInvite` | `code`, `key`, `signature`, `profile` | Use an invitation, with the public key of the new client. `profile` is the userid and the name of a new Snallian, and null for one more client. |
| `SignIn` | `client`, `signature` | Sign in with a client that has already joined. |
| `AskForMailLink` | `address`, `language` | Send a link by mail to someone who has lost all clients. Before signing in. The answer is the same whether the address is known or not. |
| `JoinLeaf` | `code` | Use an invitation to a leaf, for someone who already is a Snallian. |
| `CreateLeaf` | `path`, `leafType` | Create a leaf in one's own branch. |
| `RenameLeaf` | `leaf`, `name` | Give a leaf another name in the same branch. Only its owner may do this, and only in a branch where the owner can create leaves. |
| `AskDirect` | `snallian` | Ask someone about direct messages. |
| `AnswerDirect` | `snallian`, `isYes` | Answer the one who has asked. |
| `CloseDirect` | `leaf` | Close a channel for direct messages, so that nobody can write there. |
| `OpenDirect` | `leaf` | Undo your own `CloseDirect`. |
| `Invite` | `leaf`, `name` | Create an invitation to a leaf. Only its owner may do this. |
| `InviteGroup` | `leaf`, `maxNbrOfPeople` | Create an invitation to a leaf that many can use. It replaces the one before, if any. Only the owner of the leaf may do this. |
| `CloseGroupInvite` | `leaf` | The invitation for a group cannot be used any more. |
| `InviteClient` | `snallian` | Create an invitation for one more client. Snallians may only do this for themselves. |
| `SetMail` | `address`, `language` | Send a code to a mail address, to see if it belongs to the Snallian. |
| `ConfirmMail` | `code` | The code in the mail. |
| `RemoveMail` | `address` | The Snallian does not want to have this address any more. |
| `Snall` | `leaf`, `sendId`, `content` | Send a snall, which is what a message on snallo is called. The same `sendId` again gives no duplicate. |
| `EditSnall` | `leaf`, `snall`, `content` | Change what a snall says. `snall` is the number of its entry. Snallians may only do this with their own. |
| `DeleteSnall` | `leaf`, `snall` | Delete a snall. Snallians may only do this with their own. |
| `ReadLatest` | `leaf`, `maxNbrOfItems` | Ask for the newest entries. |
| `ReadAfter` | `leaf`, `nr`, `maxNbrOfItems` | Ask for the entries directly after number `nr`. |
| `ReadBefore` | `leaf`, `nr`, `maxNbrOfItems` | Ask for the entries directly before number `nr`, to scroll back. |
| `MarkRead` | `leaf`, `nr` | The Snallian has seen everything up to and including number `nr`. |

```json
{"type":"Hello","version":4}
{"type":"LookAtInvite","code":"kX3v"}
{"type":"CheckUserId","code":"kX3v","userId":"alma"}
{"type":"AcceptInvite","code":"kX3v","key":"MFkw","signature":"q80B","profile":{"userId":"alma","name":"Alma"}}
{"type":"AcceptInvite","code":"kX3v","key":"MFkw","signature":"q80B","profile":null}
{"type":"SignIn","client":"d1","signature":"q80B"}
{"type":"AskForMailLink","address":"alma@example.org","language":"sv"}
{"type":"JoinLeaf","code":"kX3v"}
{"type":"CreateLeaf","path":"/snallian/alma/family","leafType":"Channel"}
{"type":"RenameLeaf","leaf":"c1","name":"cousins"}
{"type":"AskDirect","snallian":"m2"}
{"type":"AnswerDirect","snallian":"m1","isYes":true}
{"type":"CloseDirect","leaf":"c4"}
{"type":"OpenDirect","leaf":"c4"}
{"type":"Invite","leaf":"c1","name":"Bo"}
{"type":"InviteGroup","leaf":"c1","maxNbrOfPeople":40}
{"type":"CloseGroupInvite","leaf":"c1"}
{"type":"InviteClient","snallian":"m1"}
{"type":"SetMail","address":"alma@example.org","language":"sv"}
{"type":"ConfirmMail","code":"123456"}
{"type":"RemoveMail","address":"alma@example.org"}
{"type":"Snall","leaf":"c1","sendId":"d1-17","content":{"type":"Plain","text":"Hej!"}}
{"type":"EditSnall","leaf":"c1","snall":42,"content":{"type":"Plain","text":"Hej Bo!"}}
{"type":"DeleteSnall","leaf":"c1","snall":42}
{"type":"ReadLatest","leaf":"c1","maxNbrOfItems":50}
{"type":"ReadAfter","leaf":"c1","nr":41,"maxNbrOfItems":50}
{"type":"ReadBefore","leaf":"c1","nr":41,"maxNbrOfItems":50}
{"type":"MarkRead","leaf":"c1","nr":42}
```

## Server to client (`ToClient`)

| `type` | Fields | Meaning |
|---|---|---|
| `Welcome` | `version`, `challenge`, `canMail`, `build`, `purgeAfterDays` | Answer to `Hello`. The challenge is random and new for each connection. `canMail` is false if the server has no mail server. `build` is which build of snallo the server has, see below. `purgeAfterDays` is how long the server keeps what has been deleted, and is left out if it is 30. |
| `InviteFound` | `code`, `invite` | Answer to `LookAtInvite`. `ForPerson` has the name of the inviter and the path of the leaf, which both can be null. It is the same for a group. `ForClient` has the name of the Snallian. |
| `UserIdChecked` | `userId`, `suggestion` | Answer to `CheckUserId`. The suggestion is the same userid if it is free, and otherwise one that is. |
| `SignedIn` | `snallian`, `client`, `snallians`, `branches`, `leaves`, `bookmarks` | The client is accepted. Who you are, the Snallians you meet somewhere, the branches where you can create leaves, the leaves you can see, and how far you have read in each. |
| `MailLinkAsked` | `address` | Answer to `AskForMailLink`. |
| `OwnClients` | `nbrOfClients`, `latest` | How many clients you have, and when the latest was added. Comes after `SignedIn`, and when one is added. |
| `MailCodeSent` | `address` | Answer to `SetMail`. The address is written in small letters. |
| `MailChanged` | `address` | Your confirmed mail address, or null if there is none. Comes after `SignedIn` if there is one, and to all your clients when it changes. Nobody else is told. |
| `Introduced` | `snallians` | Snallians that the client may not know about. It comes before anything that refers to them. |
| `LeafChanged` | `leaf` | A leaf that is new to this Snallian, or that has a new member or another path. `earlierPaths` and `closedBy` are left out if they are empty. |
| `DirectQuestions` | `toMe`, `fromMe` | Those who wait for your answer about direct messages, and those who have not said yes to you. All of them each time. Comes after `SignedIn` if there are any, and when it changes. |
| `Invited` | `name`, `code` | Answer to `Invite`, `InviteGroup` and `InviteClient`: who it is for (the path of the leaf for a group), and the code to put in the link. |
| `GroupInviteChanged` | `leaf`, `invite` | The invitation for a group: its code, how many can join, how many have joined, and the last time it works. Null if there is none. Only sent to the owner of the leaf. |
| `Entries` | `leaf`, `entries`, `lastNr` | New entries, or the answer to a `Read` message, oldest first. `lastNr` is the newest number in the leaf. |
| `MarkedRead` | `leaf`, `nr` | How far you have read. Sent to all your clients, and to nobody else. |
| `Failed` | `reason`, `sendId` | A message was not accepted. `sendId` says which one if it was a `Snall`, and is otherwise null. |

```json
{"type":"Welcome","version":4,"challenge":"9fQz","canMail":true,"build":"v0.2.0-a3bc3ba"}
{"type":"Welcome","version":4,"challenge":"9fQz","canMail":true,"build":"v0.2.5-a3bc3ba","purgeAfterDays":7}
{"type":"InviteFound","code":"kX3v","invite":{"type":"ForPerson","by":"Alma","path":"/snallian/alma/family"}}
{"type":"InviteFound","code":"kX3v","invite":{"type":"ForClient","name":"Alma"}}
{"type":"UserIdChecked","userId":"alma","suggestion":"alma2"}
{"type":"SignedIn","snallian":"m1","client":"d1","snallians":[{"id":"m1","userId":"alma","name":"Alma"}],"branches":["/snallian/alma"],"leaves":[{"id":"c2","path":"/snallian/alma/me","leafType":"Channel","owner":"m1","members":["m1"]},{"id":"c3","path":"/snallo/help","leafType":"Channel","owner":null,"members":[]}],"bookmarks":[{"leaf":"c2","nr":3},{"leaf":"c3","nr":0}]}
{"type":"MailLinkAsked","address":"alma@example.org"}
{"type":"OwnClients","nbrOfClients":2,"latest":1798041600000}
{"type":"MailCodeSent","address":"alma@example.org"}
{"type":"MailChanged","address":"alma@example.org"}
{"type":"MailChanged","address":null}
{"type":"Introduced","snallians":[{"id":"m2","userId":"bo","name":"Bo"}]}
{"type":"LeafChanged","leaf":{"id":"c1","path":"/snallian/alma/family","leafType":"Channel","owner":"m1","members":["m1","m2"]}}
{"type":"LeafChanged","leaf":{"id":"c1","path":"/snallian/alma/cousins","leafType":"Channel","owner":"m1","members":["m1","m2"],"earlierPaths":["/snallian/alma/family"]}}
{"type":"LeafChanged","leaf":{"id":"c4","path":"/snallian/alma/dm/bo","leafType":"Channel","owner":null,"members":["m1","m2"],"closedBy":["m2"]}}
{"type":"DirectQuestions","toMe":["m2"],"fromMe":[]}
{"type":"Invited","name":"Bo","code":"kX3v"}
{"type":"GroupInviteChanged","leaf":"c1","invite":{"code":"kX3v","maxNbrOfPeople":40,"nbrOfJoined":3,"until":1798646400000}}
{"type":"GroupInviteChanged","leaf":"c1","invite":null}
{"type":"Entries","leaf":"c1","entries":[{"nr":42,"event":{"type":"Snalled","by":"m1","at":1798041600000,"sendId":"d1-17","content":{"type":"Plain","text":"Hej!"}}}],"lastNr":42}
{"type":"Entries","leaf":"c1","entries":[{"nr":43,"event":{"type":"Moved","by":"m1","at":1798041600000,"from":"/snallian/alma/family","to":"/snallian/alma/cousins"}}],"lastNr":43}
{"type":"Entries","leaf":"c4","entries":[{"nr":1,"event":{"type":"SaidYes","by":"m2","at":1798041600000}}],"lastNr":1}
{"type":"Entries","leaf":"c1","entries":[{"nr":44,"event":{"type":"Edited","by":"m1","at":1798041660000,"snall":42,"content":{"type":"Plain","text":"Hej Bo!"}}}],"lastNr":44}
{"type":"Entries","leaf":"c1","entries":[{"nr":42,"event":{"type":"Snalled","by":"m1","at":1798041600000,"sendId":"d1-17","content":{"type":"Plain","text":"Hej Bo!"},"editedAt":1798041660000}}],"lastNr":44}
{"type":"Entries","leaf":"c1","entries":[{"nr":45,"event":{"type":"Deleted","by":"m1","at":1798041720000,"snall":42}}],"lastNr":45}
{"type":"Entries","leaf":"c1","entries":[{"nr":42,"event":{"type":"Snalled","by":"m1","at":1798041600000,"sendId":"d1-17","content":{"type":"Deleted","at":1798041720000}}}],"lastNr":45}
{"type":"MarkedRead","leaf":"c1","nr":42}
{"type":"Failed","reason":"BadInvite","sendId":null}
{"type":"Failed","reason":"BadMessage","sendId":"d1-17"}
```

## The Snallo Tree

Everything that is written on snallo is in a **leaf** of the Snallo Tree. The only type of leaf so far is `Channel`. A leaf has
an `id` that never changes, and a **path** that says where it is and who can see it:

| Path | Who can read and write |
|---|---|
| `/snallian/alma/me` | Only Alma. Nobody can be invited. |
| `/snallian/alma/family` | The members, which are Alma and those she has invited with a link. |
| `/snallian/alma/dm/bo` | Alma and Bo, see "Direct messages" below. |
| `/friends/all` | The members, in the same way. `/friends` is a **top branch**, which those who run snallo have given to a Snallian. |
| `/snallo/help` | All Snallians. |

- Each name in a path has 1 to 30 of the characters `a`-`z`, `0`-`9`, `_` and `-`, and does not begin or end with `-`. A userid cannot
  have `-`, so that two people are not mistaken for each other.
- Snallians can create leaves directly in their own branch, such as `/snallian/alma`, and in top branches that they have been given.
  They own what they create.
- An owner can give a leaf another name. Its earlier paths still lead to it, and nothing else can be created there. What has happened is
  also written in the leaf, as the event `Moved`.
- A leaf that a Snallian may not see gives the same answer as one that does not exist: `UnknownLeaf`.
- The path is also the address in the web browser.

## Direct messages

Two Snallians can share a **linked channel**, which nobody else can be invited to. It is one single leaf with one `id`, but the server
gives it a different path to each of them: Alma sees `/snallian/alma/dm/bo`, and Bo sees `/snallian/bo/dm/alma`. It has no `owner`.

1. Alma sends `AskDirect`. Bo gets `DirectQuestions` with Alma in `toMe`. The question has no text.
2. Bo sends `AnswerDirect`. If the answer is yes, both get `LeafChanged`, and the first entry is `SaidYes`.
3. If the answer is no, Alma is not told: Bo is still in `fromMe`, and if she asks again the answer is the same as before, and Bo is not
   told.

If both ask each other, it is a yes, also if one of them has said no before. Either of them can close the channel at any time with `CloseDirect`. Both get `LeafChanged` with `closedBy`. Both can still read, and a new
snall gives `Failed` with `NotAllowed`. Each can only undo their own closing, so if both have closed it, both have to open it. Clients
from before 2026-12-30 do not know `closedBy`, and only see that a snall is not sent.

A Snallian can only ask someone whose `id` the client has got, which means that they have met somewhere.

## Limits

| What | At most |
|---|---|
| The text of a snall | 4000 UTF-16 units |
| The name of a person | 40 UTF-16 units |
| Leaves that one Snallian owns | 100 |
| Other paths that a leaf has had | 20 |
| Snallians that one has asked about direct messages, and who have not said yes | 20 |
| `sendId` | 64 UTF-16 units |
| Age of an invitation | 7 days |
| Age of a link that is sent by mail | 60 minutes |
| Age of a code that is sent by mail | 30 minutes, and 5 attempts |
| Mails with codes to one address, and for one Snallian | 5 in 24 hours |
| Mails with links to one address | 5 in 24 hours |
| Mails of each kind in total | 200 in 24 hours |
| People who join with the same invitation for a group | 100 |
| Connections from one address at the same time | 100 |
| Failed attempts to sign in, and `AskForMailLink`, from one address | 30 in a minute |
| Entries in one answer | 200 |
| A whole message to the server | 32 KiB, and 20 levels of nested JSON |

An address that has reached one of the limits for addresses gets the HTTP status 429 when it tries to connect. After the last
failed attempt the connection is also closed. All IPv6 addresses with the same first 64 bits count as one address.

A message to the server that is larger than 32 KiB is not answered: the connection is closed. The connection is also closed
after `Failed` with `WrongVersion`, when a client has not signed in after 60 seconds and has not
shown an invitation that can be used, and when it has neither sent anything
nor answered a WebSocket ping for 75 seconds. The server sends a ping every 25 seconds.

## Signing in

A client proves that it has its private key without showing it. This is called **challenge–response**: the server sends
a random text, the *challenge*, and the client answers with a signature of it. The server checks the signature with the
public key, which it got when the client joined.

- The server stores only the public key of a client. Someone who gets hold of it still cannot sign in, which would have
  been a risk with a password.
- The challenge is new for each connection. Otherwise, someone who had copied an old signature could send it again and
  be let in.

Step by step:

1. The client sends `Hello`, and the server answers `Welcome` with a challenge.
2. The client signs the text `snallo-1:` followed by the challenge, with the private key of the client. The private
   key never leaves the client.
3. The client sends `AcceptInvite` the first time, and `SignIn` after that. The server checks the signature.
4. The server answers `SignedIn`. Until then it refuses everything else.

A challenge can be used once. After a failed attempt the client sends `Hello` again to get a new one.

The signature is ECDSA with the curve P-256 and SHA-256, which both web browsers and the JVM have built in. In Web Crypto
terms, `key` is the public key exported as `spki`, and `signature` is what `sign` returns. Both are written in Base64.

If the connection is lost before the answer to `AcceptInvite` arrives, the client cannot know if it has joined. It then
sends `AcceptInvite` again with the same code and the same key. If that client has already joined it is signed in, and
nothing else happens. For all other keys the code is used up, except that a code for a group works until it is full, too old or
closed.

The code of an invitation is placed after `#` in the link. Browsers do not send that part to the server when they
load the page, so it does not end up in log files.

## New to snallo

1. After `Welcome` the client sends `LookAtInvite`, to show who has invited the person to what. The code is not used yet.
2. The person chooses a name and a **userid**. The client asks with `CheckUserId` if the userid is free. It follows the same rule
   as a name in a path, has at least 2 characters, cannot be changed later, and is never given to anyone else.
3. The client sends `AcceptInvite`. If someone else took the userid in between, the answer is `BadUserId`, and the code still works.
4. The new Snallian gets the leaf `me`, and becomes a member of the leaf of the invitation, if it was for one.

Someone who already is a Snallian signs in as usual, and sends `LookAtInvite` and then `JoinLeaf`.

## Mail address

A Snallian can tell snallo a mail address, which is only used for getting back in without any client.

1. The client sends `SetMail`, and the server sends a mail with a code of six digits. The client sends `ConfirmMail` with it.
2. Someone who has lost all clients sends `AskForMailLink` after `Welcome`. If the address is known, a mail comes with one link for each
   Snallian who has it. The link is an ordinary invitation for one more client, but works for a shorter time.
3. The other clients of the Snallian get `OwnClients` when the link has been used.

When an address is removed or replaced, it is also removed from the disk, and links that have been sent there stop working.

## Coming back after a break

Entries in a leaf are numbered 1, 2, 3 and so on. A new client sends `ReadLatest`. After that it remembers the last
number it has seen, and sends `ReadAfter` with that number when it is connected again. While the last number it gets is
lower than `lastNr` there is more to read. The server never sends more than 200 entries at a time.

New entries can arrive before the client has got what it missed. If the first number it gets is not the one directly after
the last it has, there is a gap, and it has to ask for what is in between.

If a client is unsure whether a snall was sent, it sends it again with the same `sendId`.

## Editing and deleting

A snall that is edited or deleted keeps its number and its place. What has happened is a new entry, `Edited` or `Deleted`, where `snall` is the
number of the entry of the snall. A client that has that entry changes it: `Edited` gives it a new `content` and `editedAt`, and `Deleted` gives
it the content `Deleted`.

- The server makes the same change before it answers a `Read` message, also in the entries for earlier edits. So what a snall said before is never sent
  to anyone. It is still in the file on the server, until it is purged.
- The server **purges** its files when it starts, and then once an hour. What a snall said before it was edited or deleted is removed
  `purgeAfterDays` after that happened. Each version counts for itself. What is left of a deleted snall is who wrote it and when. Numbers stay the
  same, and clients do not notice anything.
- The answer is the new entry, to everyone who can see the leaf. If the snall already says that, or already is deleted, only the
  one who asked gets an answer, with the entry of the snall.
- A snall that is deleted cannot be edited. In a direct channel that is closed, snalls can be deleted but not edited.

## Unread

The server keeps a **bookmark** for each Snallian and leaf: the number of the last entry that the Snallian has read. What has a
higher number is unread. A client sends `MarkRead` when it has shown an entry in a window that the user is using, and the server tells all clients of the
same Snallian with `MarkedRead`. Others are never told how far someone has read.

- `Edited` and `Deleted` have numbers of their own, but a client does not count them as unread.
- A bookmark only moves forward. A lower number is answered with where the bookmark is.
- It follows with what Snallians write themselves, if they had read everything before that.
- Someone who is new in a leaf starts with everything read.

## Changing the protocol

- Names in the code are names in the JSON, so renaming a case or a field changes the protocol.
- The tests read the JSON examples in this file. Each message type must have an example, and it must be written
  exactly as the code writes it.
- `version` is increased when a change would stop older clients or servers from working.
- A field that a client or server does not know is ignored, so a field with a default value can be added without that.

`build` in `Welcome` is the version of snallo and the commit it was built from. The web client comes from the same server, so if it is another build
than that, it loads itself again. It also does so after `Failed` with `WrongVersion`. Other clients can ignore it.

## Open questions

- How does a Snallian withdraw a client that has been lost or stolen?
