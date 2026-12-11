// zio-evals: the eval library (`core`, artifact `zio-evals`) and the trajectory inspector (`inspector`, artifact
// `zio-evals-inspector`), whose page script is Scala.js (`inspector-js`, not published). Each module's settings are in
// its own build.sbt; sbt 2 applies these to every project.

organization := "com.jamesward"

scalaVersion := "3.10.1"

scalacOptions ++= Seq(
  "-language:strictEquality",
  "-deprecation",
)

fork := true

javaOptions ++= Seq(
  "-Djava.net.preferIPv4Stack=true",
  // JDK 25: suppress sun.misc.Unsafe / restricted-method warnings emitted by
  // upstream libs (scala-library, zio internals).
  "--enable-native-access=ALL-UNNAMED",
  "--sun-misc-unsafe-memory-access=allow",
)

licenses := Seq("MIT License" -> uri("https://opensource.org/licenses/MIT"))

homepage := Some(uri("https://github.com/jamesward/zio-evals"))

developers := List(
  Developer(
    "jamesward",
    "James Ward",
    "james@jamesward.com",
    uri("https://jamesward.com"),
  )
)

ThisBuild / versionScheme := Some("semver-spec")

// SkillsJars: extract agent Skills with `./sbta extractSkillsJars`
skillsJarsOutputDir := Some(file(".kiro/skills"))

libraryDependencies += "com.jamesward" % "skills" % "0.0.32" % Skills

lazy val core = project in file("core")

lazy val inspector = (project in file("inspector"))
  .enablePlugins(Tailwind4sPlugin)
  .dependsOn(core % "compile->compile;test->test")

lazy val inspectorJs = (project in file("inspector-js"))
  .enablePlugins(ScalaJSPlugin, Tailwind4sPlugin)

lazy val root = (project in file("."))
  .aggregate(core, inspector, inspectorJs)
  .settings(publish / skip := true)

// The trajectory inspector, on the given files or directories (`./sbta "inspector target/trajectories"`)
addCommandAlias("inspector", "inspector/runMain com.jamesward.zio_evals.inspector.TrajectoryInspector")
