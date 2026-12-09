name := "zio-evals-inspector-js"

libraryDependencies += "org.scala-js" % "scalajs-dom_sjs1_3" % "2.8.1"

// its classes checked against the inspector's theme, without a stylesheet of its own: the inspector's has their CSS,
// from the linked script (one of its resources)
tailwind4sSource := (LocalProject("inspector") / baseDirectory).value / "src" / "main" / "tailwind"
tailwind4sCompile / skip := true

// one script, `zio-evals-inspector/inspector.js`, in a directory the inspector takes its resources from
Compile / scalaJSModuleInitializers +=
  org.scalajs.linker.interface.ModuleInitializer.mainMethodWithArgs("com.jamesward.zio_evals.inspector.Inspector", "main").withModuleID("inspector")
// the release link (`fullLinkJS`, what goes in the inspector's jar): minified (Scala.js's own minifier), without a
// source map
Compile / fullLinkJS / scalaJSLinkerConfig ~= (_.withSourceMap(false).withMinify(true))
Compile / fullLinkJS / scalaJSLinkerOutputDirectory := target.value / "linked" / "zio-evals-inspector"

// it has no tests, and Scala.js runs tests unforked: the root's `fork` and `javaOptions` are for the JVM projects
fork := false
javaOptions := Nil

publish / skip := true
