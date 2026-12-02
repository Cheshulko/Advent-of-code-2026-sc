ThisBuild / scalaVersion := "3.10.1"
ThisBuild / organization := "cm"

lazy val root = (project in file("."))
  .settings(
    name := "advent-of-code-2026",
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked",
      "-Wunused:all",
      "-Wvalue-discard"
    ),
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.4" % Test,
    Compile / mainClass := Some("cm.Main"),
    run / fork := true
  )
