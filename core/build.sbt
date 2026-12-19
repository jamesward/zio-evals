name := "zio-evals"

libraryDependencies ++= Seq(
  "dev.zio" %% "zio"                   % Versions.zio,
  "dev.zio" %% "zio-concurrent"        % Versions.zio,
  // The eval domain types derive `Schema`; the transcript is persisted as JSON
  // by hosts via the schema-derived codec (EvalCodecs). zio-json (the AST +
  // decoders the CLI backends parse with) comes in transitively via
  // zio-schema-json.
  "dev.zio" %% "zio-schema"            % Versions.zioSchema,
  "dev.zio" %% "zio-schema-derivation" % Versions.zioSchema,
  "dev.zio" %% "zio-schema-json"       % Versions.zioSchema,
  // Derive provider structured-output JSON Schema documents from `Schema[T]`
  // via zio-http's typed OpenAPI JsonSchema model (no hand-built JSON AST).
  "dev.zio" %% "zio-http"              % Versions.zioHttp,
  // The bundled CLI agent backends (claude / kiro-cli) shell out via zio-process.
  "dev.zio" %% "zio-process"           % "0.8.2",
  "dev.zio" %% "zio-test"          % Versions.zio % Test,
  "dev.zio" %% "zio-test-sbt"      % Versions.zio % Test,
  "dev.zio" %% "zio-test-magnolia" % Versions.zio % Test,
)

// zio-schema's derivation of a case class of more than 22 fields with a required one (ATIF v2's Trajectory)
// generates code that catches Throwable (DeriveSchema.scala), which an @nowarn can't reach.
scalacOptions += "-Wconf:msg=Catching Throwable&src=.*DeriveSchema.*:s"

// ../zio-decisions or ../zio-acp listed in the gitignored .local-deps replaces its release (sbt-local-deps)
libraryDependencies ++= Seq(
  "com.jamesward" %% "zio-decisions" % "0.2.1",
  "com.jamesward" %% "zio-acp"       % "0.1.0",
)

// `ZioEvalsBuildInfo.version`: the `agent.version` of the ATIF trajectories zio-evals writes.
Compile / sourceGenerators += Def.task {
  val file = (Compile / sourceManaged).value / "com" / "jamesward" / "zio_evals" / "ZioEvalsBuildInfo.scala"
  IO.write(file,
    s"""package com.jamesward.zio_evals
       |
       |object ZioEvalsBuildInfo:
       |  val version: String = "${version.value}"
       |""".stripMargin)
  Seq(file)
}.taskValue

// The ATIF TCK adapter's classpath (core/src/test/atif-tck/run.sh runs it): `./sbta core/atifTckClasspath`.
lazy val atifTckClasspath = taskKey[Unit]("Writes the test classpath the ATIF TCK adapter runs with")
atifTckClasspath := Def.uncached {
  val converter = fileConverter.value
  val classpath = (Test / fullClasspath).value.map(a => converter.toPath(a.data)).mkString(java.io.File.pathSeparator)
  IO.write(baseDirectory.value / "target" / "atif-tck-classpath", classpath)
}
