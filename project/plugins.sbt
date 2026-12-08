addSbtPlugin("com.skillsjars" % "skillsjars-sbt-plugin" % "0.1.0")
addSbtPlugin("com.github.sbt" % "sbt-native-packager" % "1.13.0")
addSbtPlugin("org.webjars" % "sbt-webjars" % "0.0.8")
addSbtPlugin("com.jamesward" % "sbt-reload" % "0.0.8")
// Load environment variables from a .env file for tests
addSbtPlugin("nl.gn0s1s" % "sbt-dotenv" % "3.4.0")
// sibling checkouts listed in a gitignored .local-deps instead of their releases
addSbtPlugin("com.jamesward" % "sbt-local-deps" % "0.0.1")
