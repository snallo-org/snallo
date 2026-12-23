# snallo

A messaging app in Scala, at an early stage: there is nothing to run yet.

| Where | What |
|---|---|
| [common/](common) | Data model, protocol and rules, shared by the server (JVM) and the clients (JS) |
| [PROTOCOL.md](PROTOCOL.md) | How clients and server talk to each other |
| [snallo-reqt](https://github.com/snallo-org/snallo-reqt) | Requirements, proposals and bug reports |
| [get.snallo.org](https://github.com/snallo-org/get.snallo.org) | The web page for getting snallo |

## Build

You need a JDK (21 or later), [sbt](https://www.scala-sbt.org) and [Node.js](https://nodejs.org).

```
sbt test
```

This runs the tests of `common/` on both the JVM and Node.js.

## Contributing

Code is written by the maintainers. Ideas and bug reports are welcome in
[snallo-reqt](https://github.com/snallo-org/snallo-reqt/blob/main/CONTRIBUTING.md).

## License

[BSD 2-Clause](LICENSE)
