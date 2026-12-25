import sbtassembly.AssemblyPlugin.autoImport.*
import sbtassembly.MergeStrategy

ThisBuild / scalaVersion := "3.3.6"
ThisBuild / version := "4.6.9"
ThisBuild / organization := "com.exerinity"

lazy val root = (project in file("."))
  .settings(
    name := "ex3",
    libraryDependencies ++= Seq(
      "net.dv8tion" % "JDA" % "5.2.2",
      "ch.qos.logback" % "logback-classic" % "1.5.16",
      "io.github.cdimascio" % "dotenv-java" % "3.1.0",
      "org.apache.pdfbox" % "pdfbox" % "3.0.3"
    ),
    Compile / mainClass := Some("com.exerinity.ex3.Main"),
    Compile / unmanagedSources / excludeFilter := HiddenFileFilter || "eval.scala" || "eval_runtime.scala",
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked"
    ),
    Compile / compile / javacOptions ++= Seq("--release", "21"),
    assembly / assemblyJarName := "ex3.jar",
    Compile / resourceGenerators += Def.task {
      val out = (Compile / resourceManaged).value / "ex3_scala.version"
      IO.write(out, scalaVersion.value)
      Seq(out)
    },
    assembly / assemblyMergeStrategy := {
      case PathList("META-INF", "MANIFEST.MF")    => MergeStrategy.discard
      case PathList("META-INF", "services", _*)  => MergeStrategy.filterDistinctLines
      case PathList("META-INF", _*)              => MergeStrategy.discard
      case PathList("module-info.class")         => MergeStrategy.discard
      case _                                       => MergeStrategy.first
    }
  )
