# snallo

A messaging app in Scala, at an early stage: write notes to yourself, and chat in channels that you invite others to, from your web browser.

| Where | What |
|---|---|
| [common/](common) | Data model, protocol and rules, shared by the server (JVM) and the clients (JS) |
| [server/](server) | The server: rules, storage and network. It also hands out the web client |
| [clients/core/](clients/core) | What all clients have in common: rules, connection and key |
| [clients/web/](clients/web) | The client for web browsers |
| [AGENTS.md](AGENTS.md) | Rules and pitfalls, for agents and humans |
| [PROTOCOL.md](PROTOCOL.md) | How clients and server talk to each other |
| [snallo-reqt](https://github.com/snallo-org/snallo-reqt) | Requirements, proposals and bug reports |
| [get.snallo.org](https://github.com/snallo-org/get.snallo.org) | The web page for getting snallo |

## Build

You need a JDK (25 or later), [sbt](https://www.scala-sbt.org) and [Node.js](https://nodejs.org).

```
sbt test
```

This runs all tests. Those of `common/` run on both the JVM and Node.js. Some tests use Chrome or Chromium without a window
and with a temporary profile, and are skipped if it is not installed. They save pictures in `server/target/pictures`.

## Run the server on your own computer

```
sbt "server/run invite-admin Alma"
sbt "server/run run"
```

The first command prints an invitation link for the first Snallian, who then invites others to a channel, one at a time or with a link for a group. The second starts the server at `localhost:8080`, where you open the link, and
stores everything in the directory `data`. For more, see `sbt "server/run help"`. The link works for 7 days.
To give someone a top branch, such as `/friends`: `sbt "server/run give-branch friends alma"`.
To try if it can send mail: `sbt "server/run try-mail alma@example.org"`, after setting `mail.*`.
To change the settings, copy
[snallo.conf.example](snallo.conf.example) to `snallo.conf`.

## Build a container

```
sbt server/stage
podman build -t snallo .
```

The first command gathers the program in `server/target/app`. The image has the program and a Java runtime, but no settings
and no data: see the comments in the [Containerfile](Containerfile).

## Contributing

Code is written by the maintainers. Ideas and bug reports are welcome in
[snallo-reqt](https://github.com/snallo-org/snallo-reqt/blob/main/CONTRIBUTING.md).

## License

[BSD 2-Clause](LICENSE)
