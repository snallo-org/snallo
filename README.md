# snallo

A messaging app in Scala, at an early stage: there is a server, but no client yet.

| Where | What |
|---|---|
| [common/](common) | Data model, protocol and rules, shared by the server (JVM) and the clients (JS) |
| [server/](server) | The server: rules, storage and network |
| [AGENTS.md](AGENTS.md) | Rules and pitfalls, for agents and humans |
| [PROTOCOL.md](PROTOCOL.md) | How clients and server talk to each other |
| [snallo-reqt](https://github.com/snallo-org/snallo-reqt) | Requirements, proposals and bug reports |
| [get.snallo.org](https://github.com/snallo-org/get.snallo.org) | The web page for getting snallo |

## Build

You need a JDK (25 or later), [sbt](https://www.scala-sbt.org) and [Node.js](https://nodejs.org).

```
sbt test
```

This runs all tests. Those of `common/` run on both the JVM and Node.js.

## Run the server on your own computer

```
sbt "server/run invite-admin Alma"
sbt "server/run run"
```

The first command prints an invitation link for the first member. The second starts the server at `localhost:8080` and
stores everything in the directory `data`. For more, see `sbt "server/run help"`. To change the settings, copy
[snallo.conf.example](snallo.conf.example) to `snallo.conf`.

## Contributing

Code is written by the maintainers. Ideas and bug reports are welcome in
[snallo-reqt](https://github.com/snallo-org/snallo-reqt/blob/main/CONTRIBUTING.md).

## License

[BSD 2-Clause](LICENSE)
