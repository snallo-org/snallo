ThisBuild / organization := "org.snallo"
ThisBuild / version      := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := "3.9.0"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Wunused:all")

lazy val root = project
  .in(file("."))
  .aggregate(common.jvm, common.js)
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
