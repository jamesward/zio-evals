organization := "com.jamesward"

name := "zio-evals"

scalaVersion := "3.10.1"

scalacOptions ++= Seq(
  "-language:strictEquality",
  "-deprecation",
)

val zioVersion       = "2.1.27"
val zioSchemaVersion = "1.9.2"

val useLocal = sys.props.contains("local")
// -Dlocal: zio-decisions and zio-acp from their sibling checkouts instead of their releases. The paths are relative,
// so sbt resolves them against this build's directory, also when another build loads this one with -Dlocal.
val localDecisionsCheckout = file("../zio-decisions")
val localAcpCheckout = file("../zio-acp")
libraryDependencies ++= Seq(
  "dev.zio" %% "zio"                   % zioVersion,
  "dev.zio" %% "zio-concurrent"        % zioVersion,
  // The eval domain types derive `Schema`; the transcript is persisted as JSON
  // by hosts via the schema-derived codec (EvalCodecs). zio-json (the AST +
  // decoders the CLI backends parse with) comes in transitively via
  // zio-schema-json.
  "dev.zio" %% "zio-schema"            % zioSchemaVersion,
  "dev.zio" %% "zio-schema-derivation" % zioSchemaVersion,
  "dev.zio" %% "zio-schema-json"       % zioSchemaVersion,
  // Derive provider structured-output JSON Schema documents from `Schema[T]`
  // via zio-http's typed OpenAPI JsonSchema model (no hand-built JSON AST).
  "dev.zio" %% "zio-http"              % "3.12.0",
  // The bundled CLI agent backends (claude / kiro-cli) shell out via zio-process.
  "dev.zio" %% "zio-process"           % "0.8.2",

  "dev.zio" %% "zio-test"          % zioVersion % Test,
  "dev.zio" %% "zio-test-sbt"      % zioVersion % Test,
  "dev.zio" %% "zio-test-magnolia" % zioVersion % Test,
)

libraryDependencies ++= (if useLocal then Nil else Seq(
  "com.jamesward" %% "zio-decisions" % "0.2.0",
  "com.jamesward" %% "zio-acp"       % "0.1.0",
))

lazy val root = (project in file(".")).dependsOn(
  (if !useLocal then Nil else List(localDecisionsCheckout, localAcpCheckout).map { dir =>
    RootProject(dir): ClasspathDep[ProjectReference]
  }) *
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

libraryDependencies += "com.jamesward" % "skills" % "0.0.30" % Skills
