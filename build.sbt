ThisBuild / scalaVersion := "3.3.3"

lazy val root = (project in file("."))
  .settings(
    name    := "pi-movies-pfr",
    version := "0.1.0",
    scalacOptions ++= Seq("-deprecation", "-feature")
  )
