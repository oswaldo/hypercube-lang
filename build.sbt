val scala3Version = "3.3.3"

lazy val root = project
  .in(file("."))
  .settings(
    name := "hypercube-compiler",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    libraryDependencies += "org.scalameta" %% "munit" % "1.2.4" % Test,
    libraryDependencies += "org.parboiled" %% "parboiled" % "2.5.1"
  )
