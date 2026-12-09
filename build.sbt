// PRG2104 Assignment 2 - Group 23 - WFP food prices, Sierra Leone
ThisBuild / scalaVersion := "3.3.6"
ThisBuild / organization := "edu.sunway.prg2104"

lazy val root = (project in file("."))
  .settings(
    name := "PRG2104-A2-Group23",
    version := "1.0",
    scalacOptions ++= Seq("-deprecation", "-feature"),
    libraryDependencies += "org.scalameta" %% "munit" % "1.1.1" % Test
  )
