name := "zio-evals-inspector"

libraryDependencies ++= Seq(
  "dev.zio" %% "zio-http"     % Versions.zioHttp,
  "dev.zio" %% "zio-test"     % Versions.zio % Test,
  "dev.zio" %% "zio-test-sbt" % Versions.zio % Test,
)

// Its stylesheet: Tailwind compiled in the build (tailwind4s) from src/main/tailwind/inspector.css, for the classes of
// its pages and of its script (the linked inspector.js, one of its resources), into the resources it serves as /static
tailwind4sTarget := (Compile / resourceManaged).value / "zio-evals-inspector"

// Its script, linked for release from inspector-js, as the resource `zio-evals-inspector/inspector.js`
Compile / unmanagedResourceDirectories +=
  (LocalProject("inspectorJs") / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value.getParentFile
Compile / unmanagedResources := (Compile / unmanagedResources).dependsOn(LocalProject("inspectorJs") / Compile / fullLinkJS).value
