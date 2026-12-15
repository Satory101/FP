ThisBuild / scalaVersion := "2.13.18"
ThisBuild / organization := "student"
name := "FP1"
version := "1.0.0"
Compile / mainClass := Some("cleaner.Main")
Compile / run / fork := true
Compile / run / connectInput := true
scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Xlint")
Test / test := (Test / runMain).toTask(" cleaner.RegressionTest").value

lazy val writeRuntimeClasspath = taskKey[File]("Write classpath for the standalone JAR builder")
writeRuntimeClasspath := {
  val entries = (Compile / fullClasspath).value
  val output = target.value / "runtime-classpath.txt"
  IO.writeLines(output, entries.map(entry => entry.data.getAbsolutePath))
  output
}
