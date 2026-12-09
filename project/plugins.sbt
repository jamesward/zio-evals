addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")
addSbtPlugin("com.skillsjars" % "skillsjars-sbt-plugin" % "0.1.0")
// The trajectory inspector's Tailwind classes (`tw"…"`), checked when they compile and compiled into its stylesheet
addSbtPlugin("com.jamesward" % "sbt-tailwind4s" % "0.0.4")
// sibling checkouts listed in a gitignored .local-deps instead of their releases
addSbtPlugin("com.jamesward" % "sbt-local-deps" % "0.0.1")
addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")
