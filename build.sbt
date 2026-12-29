ThisBuild / organization := "org.snallo"
ThisBuild / version      := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := "3.10.1"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Wunused:all")

/** Some libraries are built with an older Scala, where a lazy val uses sun.misc.Unsafe. Java 24 and later warn about that.
  * The Containerfile has the same option.
  */
val quietAboutUnsafe = "--sun-misc-unsafe-memory-access=allow"

lazy val stage = taskKey[File]("Gathers all that is needed to run the server in one directory")

lazy val root = project
  .in(file("."))
  .aggregate(common.jvm, common.js, server, clientCore, clientWeb)
  .settings(publish / skip := true)

/** Data and pure functions, used by the server (JVM) and the clients (JS). */
lazy val common = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("common"))
  .settings(
    name := "snallo-common",
    libraryDependencies += "com.lihaoyi"   %%% "upickle" % "4.4.3",
    libraryDependencies += "org.scalameta" %%% "munit"   % "1.3.7" % Test,
  )
  .jvmSettings(
    // Tests that read files, such as the examples in PROTOCOL.md.
    Test / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "common/src/test/scala-jvm",
  )

lazy val server = project
  .in(file("server"))
  .dependsOn(common.jvm)
  .settings(
    name := "snallo-server",
    libraryDependencies ++= Seq(
      "org.eclipse.jetty"           % "jetty-server"                 % "12.1.16",
      "org.eclipse.jetty.websocket" % "jetty-websocket-jetty-server" % "12.1.16",
      "org.slf4j"                   % "slf4j-simple"                 % "2.0.20",
      "org.scalameta"              %% "munit"                        % "1.3.7" % Test,
    ),
    run / fork          := true,
    run / javaOptions   += quietAboutUnsafe,
    run / outputStrategy := Some(StdoutOutput),
    run / baseDirectory := (ThisBuild / baseDirectory).value,
    Test / fork         := true,
    Test / javaOptions  += quietAboutUnsafe,
    Test / testForkedParallel := true, // the suites do not depend on each other, and some of them wait a lot
    stage := {
      val target = (ThisBuild / baseDirectory).value / "server" / "target" / "app"
      IO.delete(target)
      (Runtime / fullClasspathAsJars).value.map(_.data).foreach(jar => IO.copyFile(jar, target / jar.getName))
      target
    },
    // The web client is part of the server, so that the page and the WebSocket have the same address.
    Compile / resourceGenerators += Def.task {
      val linked = (clientWeb / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      val pages  = (clientWeb / Compile / sourceDirectory).value / "web"
      val target = (Compile / resourceManaged).value / "web"
      val copies = (linked / "main.js" -> target / "main.js") +:
        IO.listFiles(pages).toSeq.map(f => f -> target / f.getName)
      IO.copy(copies).toSeq
    }.dependsOn(clientWeb / Compile / fullLinkJS).taskValue,
  )

/** What all clients have in common: the rules, and the connection to the server. */
lazy val clientCore = project
  .in(file("clients/core"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(common.js)
  .settings(
    name := "snallo-client-core",
    libraryDependencies += "org.scala-js"  %%% "scalajs-dom" % "2.8.1",
    libraryDependencies += "org.scalameta" %%% "munit"       % "1.3.7" % Test,
  )

/** The client for web browsers. The server hands it out. */
lazy val clientWeb = project
  .in(file("clients/web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(clientCore)
  .settings(
    name := "snallo-client-web",
    libraryDependencies += "com.raquo"     %%% "laminar" % "17.2.1",
    libraryDependencies += "org.scalameta" %%% "munit"   % "1.3.7" % Test,
    scalaJSUseMainModuleInitializer := true,
  )
