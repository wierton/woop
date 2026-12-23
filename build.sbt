name := "njumips"
version := "3.3.0"
scalaVersion := "2.13.18"

Compile / scalaSource := baseDirectory.value / "core"

val chiselVersion = "7.17.0"
libraryDependencies += "org.chipsalliance" %% "chisel" % chiselVersion
addCompilerPlugin(("org.chipsalliance" % "chisel-plugin" % chiselVersion).cross(CrossVersion.full))

scalacOptions ++= Seq("-language:reflectiveCalls", "-deprecation", "-feature")
