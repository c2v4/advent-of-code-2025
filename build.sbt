ThisBuild / scalaVersion := "3.3.1"
ThisBuild / organization := "com.aoc"

lazy val root = (project in file("."))
  .settings(
    name := "advent-of-code-2025",
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % "3.2.17" % Test
    )
  )
