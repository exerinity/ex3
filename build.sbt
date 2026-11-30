import sbtassembly.AssemblyPlugin.autoImport.*
import sbtassembly.MergeStrategy

ThisBuild / scalaVersion := "3.3.6"
ThisBuild / version := "2.0.0-SNAPSHOT"
ThisBuild / organization := "com.exerinity"

lazy val root = (project in file("."))
  .settings(
    name := "ex3",
    libraryDependencies ++= Seq(
      "net.dv8tion" % "JDA" % "5.2.2",
      "ch.qos.logback" % "logback-classic" % "1.5.16",
      "io.github.cdimascio" % "dotenv-java" % "3.1.0",
      "org.scala-lang" %% "scala3-compiler" % "3.3.6"
    ),
    Compile / mainClass := Some("com.exerinity.ex3.Main"),
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked"
    ),
    assembly / assemblyJarName := "ex3.jar",
    Compile / resourceGenerators += Def.task {
      val out = (Compile / resourceManaged).value / "ex3_scala.version"
      IO.write(out, scalaVersion.value)
      Seq(out)
    },
    assembly / assemblyMergeStrategy := {
      case PathList("META-INF", "MANIFEST.MF")    => MergeStrategy.discard
      case PathList("META-INF", _*)              => MergeStrategy.discard
      case PathList("module-info.class")         => MergeStrategy.discard
      case _                                       => MergeStrategy.first
    }
  )
