ThisBuild / scalaVersion := "3.9.0"
ThisBuild / organization := "city-symphony"
ThisBuild / version := "0.1.0"

lazy val root = (project in file("."))
  .settings(
    name := "part-transposer",
    // Zero runtime dependencies: HTTP uses the JDK built-in httpserver.
    libraryDependencies += "org.scalameta" %% "munit" % "1.0.2" % Test,
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked",
      "-Wunused:all"
    )
  )
