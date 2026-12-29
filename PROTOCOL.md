# snallo protocol

**Status: version 2 (2026-12-29).** It may change without a new version number until alpha is released. The messages are defined in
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
| `AcceptInvite` | `code`, `key`, `signature` | Use an invitation, with the public key of the new client. |
| `SignIn` | `client`, `signature` | Sign in with a client that has already joined. |
| `Invite` | `name` | Create an invitation for a new Snallian. In alpha only an admin may do this. |
| `InviteClient` | `snallian` | Create an invitation for one more client of a Snallian. Snallians may do this for themselves, and an admin for anyone. |
| `Snall` | `channel`, `sendId`, `content` | Send a snall, which is what a message on snallo is called. The same `sendId` again gives no duplicate. |
| `ReadLatest` | `channel`, `maxNbrOfItems` | Ask for the newest entries. |
| `ReadAfter` | `channel`, `nr`, `maxNbrOfItems` | Ask for the entries directly after number `nr`. |
| `ReadBefore` | `channel`, `nr`, `maxNbrOfItems` | Ask for the entries directly before number `nr`, to scroll back. |

```json
{"type":"Hello","version":2}
{"type":"AcceptInvite","code":"kX3v","key":"MFkw","signature":"q80B"}
{"type":"SignIn","client":"d1","signature":"q80B"}
{"type":"Invite","name":"Alma"}
{"type":"InviteClient","snallian":"m1"}
{"type":"Snall","channel":"c1","sendId":"d1-17","content":{"type":"Plain","text":"Hej!"}}
{"type":"ReadLatest","channel":"c1","maxNbrOfItems":50}
{"type":"ReadAfter","channel":"c1","nr":41,"maxNbrOfItems":50}
{"type":"ReadBefore","channel":"c1","nr":41,"maxNbrOfItems":50}
```

## Server to client (`ToClient`)

| `type` | Fields | Meaning |
|---|---|---|
| `Welcome` | `version`, `challenge` | Answer to `Hello`. The challenge is random and new for each connection. |
| `SignedIn` | `snallian`, `client`, `snallians`, `channels` | The client is accepted. Who you are, who the Snallians are, and the channels. |
| `SnallianJoined` | `snallian` | A new Snallian has joined. |
| `Invited` | `name`, `code` | Answer to `Invite` and `InviteClient`: the name of the Snallian, and the code to put in the link. |
| `Entries` | `channel`, `entries`, `lastNr` | New entries, or the answer to a `Read` message, oldest first. `lastNr` is the newest number in the channel. |
| `Failed` | `reason`, `sendId` | A message was not accepted. `sendId` says which one if it was a `Snall`, and is otherwise null. |

```json
{"type":"Welcome","version":2,"challenge":"9fQz"}
{"type":"SignedIn","snallian":"m1","client":"d1","snallians":[{"id":"m1","name":"Alma","invitedBy":null}],"channels":[{"id":"c1","name":"family"}]}
{"type":"SnallianJoined","snallian":{"id":"m2","name":"Bo","invitedBy":"m1"}}
{"type":"Invited","name":"Bo","code":"kX3v"}
{"type":"Entries","channel":"c1","entries":[{"nr":42,"event":{"type":"Snalled","by":"m1","at":1798041600000,"sendId":"d1-17","content":{"type":"Plain","text":"Hej!"}}}],"lastNr":42}
{"type":"Failed","reason":"BadInvite","sendId":null}
{"type":"Failed","reason":"BadMessage","sendId":"d1-17"}
```

## Limits

| What | At most |
|---|---|
| The text of a snall | 4000 UTF-16 units |
| A name | 40 UTF-16 units |
| `sendId` | 64 UTF-16 units |
| Age of an invitation | 7 days |
| Connections from one address at the same time | 20 |
| Failed attempts to sign in from one address | 10 in a minute |
| Entries in one answer | 200 |
| A whole message to the server | 32 KiB, and 20 levels of nested JSON |

An address that has reached one of the limits for addresses gets the HTTP status 429 when it tries to connect. After the tenth
failed attempt the connection is also closed. All IPv6 addresses with the same first 64 bits count as one address.

A message to the server that is larger than 32 KiB is not answered: the connection is closed. The connection is also closed
after `Failed` with `WrongVersion`, when a client has not signed in after 60 seconds, and when it has neither sent anything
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
nothing else happens. For all other keys the code is used up.

The code of an invitation is placed after `#` in the link. Browsers do not send that part to the server when they
load the page, so it does not end up in log files.

## Coming back after a break

Entries in a channel are numbered 1, 2, 3 and so on. A new client sends `ReadLatest`. After that it remembers the last
number it has seen, and sends `ReadAfter` with that number when it is connected again. While the last number it gets is
lower than `lastNr` there is more to read. The server never sends more than 200 entries at a time.

New entries can arrive before the client has got what it missed. If the first number it gets is not the one directly after
the last it has, there is a gap, and it has to ask for what is in between.

If a client is unsure whether a snall was sent, it sends it again with the same `sendId`.

## Changing the protocol

- Names in the code are names in the JSON, so renaming a case or a field changes the protocol.
- The tests read the JSON examples in this file. Each message type must have an example, and it must be written
  exactly as the code writes it.
- `version` is increased when a change would stop older clients or servers from working.

## Open questions

- How does a Snallian withdraw a client that has been lost or stolen?
- Who may see who has invited whom? In this version all Snallians can.
