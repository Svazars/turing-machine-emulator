ThisBuild / version := "0.2.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.10.1"

ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:all",
  "-Wvalue-discard"
)

Compile / mainClass := Some("nsu.turing.Main")

libraryDependencies ++= Seq(
  "org.scalatest" %% "scalatest" % "3.2.15" % Test,
  "com.github.scopt" %% "scopt" % "4.2.0"
)

lazy val root = (project in file("."))
  .settings(
    name := "turing-machine-emulator",
    idePackagePrefix := Some("nsu.turing")
  )
