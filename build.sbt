name := "soness"

scalaVersion := "3.10.1"

scalacOptions ++= Seq(
  "-language:strictEquality",
  "-deprecation",
  "-Werror",
)

// SkillsJars: extract agent Skills with `./sbta extractSkillsJars`, into the cross-client location (`.agents/skills`,
// which soness reads too)
skillsJarsOutputDir := Some(file(".agents/skills"))

val zioVersion = "2.1.27"

// Changing a library and soness together: list its checkout in the gitignored `.local-deps` (sbt-local-deps), and
// its dependency below comes from that source instead of the release (see AGENTS.md)
libraryDependencies ++= Seq(
  "com.jamesward" %% "zio-acp"       % "0.1.0",
  "com.jamesward" %% "zio-bedrock"   % "0.2.1",
  "com.jamesward" %% "zio-http-mcp"  % "0.16.2",
  "com.jamesward" %% "zio-decisions" % "0.2.0",
  "com.jamesward" %% "zio-evals"     % "0.6.0" % Test,
  // zio-evals' trajectory inspector (`./sbta inspector`; `TrajectoriesSpec` checks the trajectories with its index)
  "com.jamesward" %% "zio-evals-inspector" % "0.6.0" % Test,
)

libraryDependencies ++= Seq(
  "dev.zio"       %% "zio"             % zioVersion,
  "dev.zio"       %% "zio-http"        % "3.12.0",
  "dev.zio"       %% "zio-logging"     % "2.5.5",

  "dev.zio"       %% "zio-test"     % zioVersion % Test,
  "dev.zio"       %% "zio-test-sbt" % zioVersion % Test,

  "com.jamesward" % "skills" % "0.0.32" % Skills,
)

enablePlugins(JavaAppPackaging)

// `nativeImage`: soness as a native executable (`project/NativeImage.scala`), built in a container
enablePlugins(NativeImage)

Compile / mainClass := Some("com.jamesward.soness.Main")

fork := true

// Load .env variables for tests using sbt-dotenv
Test / envFileName := ".env"
// and `target/eval.env`, while it's there: one eval run's settings (the development build's eval gate, `dev.Improve`)
Test / envVars := Def.uncached {
  val run = baseDirectory.value / "target" / "eval.env"
  val settings =
    if (run.exists) IO.readLines(run).flatMap(_.split("=", 2) match { case Array(k, v) => Some(k.trim -> v); case _ => None }).toMap
    else Map.empty[String, String]
  (Test / envFromFile).value ++ settings
}

javaOptions ++= Seq(
  "--enable-native-access=ALL-UNNAMED",
  "--sun-misc-unsafe-memory-access=allow",
)

// Specs have main methods too; only Compile has an application entry point.
Test / mainClass := None

// The trajectory inspector (zio-evals') is Test's app, on the development build's trajectories (`Trajectories`) and the
// evals' (beside their logs, `AcpSubprocess.debugEnv`): `./sbta inspector`
Test / run / mainClass := Some("com.jamesward.zio_evals.inspector.TrajectoryInspector")
// (`runMain`: the thin client's `Test/run` forked without a source dependency's classes)
// Tools for iterating on soness (`dev.tools.Tools`): `./sbta "tools <command> …"`
addCommandAlias("tools", "Test/runMain com.jamesward.soness.dev.tools.Tools")
addCommandAlias("inspector", "Test/runMain com.jamesward.zio_evals.inspector.TrajectoryInspector target/trajectories target/evals/logs")

// The subprocess specs launch soness's Main on the runtime classpath, and test fixtures (the stdio MCP server
// standing in for IntelliJ IDEA's) on the test classpath.
Test / javaOptions ++= Def.uncached {
  val converter = fileConverter.value
  def classpath(entries: Classpath) = entries.map(entry => converter.toPath(entry.data).toFile).mkString(java.io.File.pathSeparator)
  Seq(
    s"-Dsoness.classpath=${classpath((Runtime / fullClasspath).value)}",
    s"-Dsoness.testClasspath=${classpath((Test / fullClasspath).value)}",
  )
}

// The development build: soness with self-improvement (`com.jamesward.soness.dev`: its extension and entry point are
// test code, which production soness doesn't ship). `Test / stage` stages it like `stage`, into `test-stage/` under
// the target: `bin/soness-dev`, with its own copies of the jars in `lib/` (under their own names; the launcher lists
// them in classpath order), so a later build doesn't change a running one.
Test / stage := Def.uncached {
  val converter = fileConverter.value
  val out = target.value / "test-stage"
  val lib = out / "lib"
  IO.delete(out)
  IO.createDirectory(lib)
  val entries = (Test / fullClasspath).value.map(entry => converter.toPath(entry.data).toFile).filter(_.exists)
  // each entry under its own name (a directory of classes as a jar of it); a name taken already gets a number
  val names = entries.foldLeft(Vector.empty[String]) { (taken, file) =>
    val base = if (file.isDirectory) s"${file.getParentFile.getName}-${file.getName}.jar" else file.getName
    val name = Iterator.from(1).map(n => if (n == 1) base else base.stripSuffix(".jar") + s"-$n.jar").find(n => !taken.contains(n)).get
    if (file.isDirectory) IO.zip(Path.allSubpaths(file), lib / name, None) else IO.copyFile(file, lib / name)
    taken :+ name
  }
  val classpath = names.map(n => "$here/lib/" + n).mkString(":")
  val options = (Compile / javaOptions).value.mkString(" ")
  val bin = out / "bin" / "soness-dev"
  IO.write(bin,
    s"""#!/usr/bin/env bash
       |# soness's development build (with self-improvement), staged by `Test / stage`
       |here="$$(cd "$$(dirname "$${BASH_SOURCE[0]}")/.." && pwd)"
       |exec java $options $${JAVA_OPTS:-} -cp "$classpath" com.jamesward.soness.dev.Main "$$@"
       |""".stripMargin)
  bin.setExecutable(true)
  // a goal, then soness improving itself from how it went (`com.jamesward.soness.dev.GoalRun`)
  val goal = out / "bin" / "soness-goal"
  IO.write(goal,
    s"""#!/usr/bin/env bash
       |# a goal for soness, then soness improving itself from how it went, staged by `Test / stage`
       |here="$$(cd "$$(dirname "$${BASH_SOURCE[0]}")/.." && pwd)"
       |exec java $options $${JAVA_OPTS:-} -cp "$classpath" com.jamesward.soness.dev.GoalRun "$$@"
       |""".stripMargin)
  goal.setExecutable(true)
  out
}
