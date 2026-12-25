# AGENTS.md — soness

`soness` (System One Harness) is an agent harness served only as an ACP agent over stdio (`com.jamesward.soness.Main`), staged with
sbt-native-packager. Jev (zio-decisions' `AgentLoop`) orchestrates the session's MCP tools, choosing one tool or an
ending at each step, and a Bedrock LLM (zio-bedrock) writes the chosen tool's arguments and the reply; Bedrock is never given the session's tools to call (structured output or text only; on Mantle structured output is a single forced function call, see README). The decision
model is pluggable (zio-decisions' `DecisionModel`; soness's `DecisionModels` picks the provider from
`SONESS_DECISION_MODEL`: `jev`, zio-decisions' `typesafe.TypeSafe`, or `openai`, its `openai.OpenAI`): orchestration
code asks `DecisionModel`, never a provider directly. A new provider is a `DecisionModels.Provider` that builds a `DecisionModel`. See
`README.md` for configuration and the protocol surface.

Follow the `zen-of-projects` Skill (extract with `./sbta extractSkillsJars` into `.agents/skills/`); this file records only project-specific
facts and exceptions.

## Skills

- `zen-of-scala` — Scala 3 / ZIO idioms for all code and review.
- `zen-of-james` — design, domain modeling, effects, and testing principles.
- `zen-of-projects` — project/build conventions.

## Exceptions to zen-of-projects

- zio-acp, zio-bedrock, zio-http-mcp, zio-decisions and (tests only) zio-evals are released artifacts. To change one
  and soness together, list its checkout in the gitignored `.local-deps` (sbt-local-deps; one directory a line, `#`
  for off): `../zio-acp`, `../zio-bedrock`, `../zio-http-mcp`, `../zio-decisions`, `../zio-evals`. Its dependency in
  `build.sbt` then comes from that source, in the same configuration (zio-evals in Test only); editing the file
  reloads the build at the next command, and `localDeps` shows what it replaces. After switching, delete
  `target/out/jvm/scala-3.10.1/zio-*` if a sibling's classes show as `Not found`. The branch
  `atif-trajectories` needs zio-evals from source (its `atif` and inspector aren't released yet).
- zio-evals (and its inspector) stay at 0.6.0, and so zio-decisions at 0.2.0 (zio-evals 0.6.0 depends on it): zio-evals 0.7.0
  replaces the ATIF model (`Step.Agent`, `Step.System` and `subagentTrajectories` are gone), which breaks the trajectory
  recording and viewing test code (`trajectory/Trajectories`, `Rendering`, `TrajectoriesSpec`, `dev/TrajectoryView`: 98 compile
  errors). Migrate those to the new ATIF, then take zio-evals 0.7.0 and zio-decisions 0.2.1 together.
- `src/test/scala/com/jamesward/zio_decisions/typesafe/FakeJev.scala` (and `JevDecisionEvalSpec`) are in
  zio-decisions' `typesafe` package because `FakeJev` is a `TypeSafe.Transport`, which with its wire types is
  package-private there.

## Build, Test & Dev Workflow

- Use the MCP server `sbta` (this build's `./sbta --mcp`) for all sbt work: build, test and run
  with `compile`, `test` (`tests` for specific classes, `full` for all), `run`, `clean` and
  `publish-local`; inspect the build with `projects`, `test-names`, `main-classes`, `dependencies` and
  `show`. Use `sbt-task` for any other command (e.g. `reload`, `stage`) and `list-tasks` to find tasks. Don't run
  `sbt` or `./sbta` in a shell while the MCP tools are available; if the server is unavailable, say so and
  fall back to `./sbta <command>`.
- After editing Scala 3 sources, check them with `check` (pass the edited files: a fast type check
  without compiling; `"scope":"module"` after changing an API), then run `compile` and `test` before
  declaring the work done.
- For Scala symbols use `glob-search` (find or list), `inspect` (members and signatures) and
  `symbol-location` (source location) rather than text search or guessing APIs. JavaDoc/ScalaDoc
  lookups are the proxied javadocs.dev tools of the same server.
- The `sbta` server is registered for Kiro in `.kiro/settings/mcp.json` and in `.mcp.json` (Claude Code, and soness
  itself, which loads a project's `.mcp.json`: soness builds soness through it); `./sbta --mcp --setup <client>` adds
  it for others; it needs macOS or Linux.
- Commands (CLI fallback form):
  - `./sbta "Test / compile; testFull; stage"` — full validation (what CI runs).
  - `./sbta "testOnly *HarnessSpec"` — a single spec.
- The native executable (GraalVM native-image; 64-bit Linux, amd64 and arm64): `./sbta nativeImage` builds it in a
  container (`project/native/Dockerfile`: GraalVM Community from its release, checked against the release's SHA-256,
  plus UPX, for the host's architecture, so it needs Docker and not a local GraalVM, which NixOS makes hard),
  compressed with UPX unless `-Dnative.upx=false`. It's `project/NativeImage.scala` (an auto plugin; its options are
  `nativeImageOptions`) and takes about 5 minutes. The Dockerfile's `GRAALVM_TAG`, `GRAALVM_JDK` and `GRAALVM_RELEASE` are the GraalVM
  version (the latest release of github.com/graalvm/graalvm-ce-builds; the ghcr.io image lags it by months) and
  `UPX_VERSION` is UPX's: bump them with the other dependencies. Size, measured: GraalVM 25.0.2 gave 99 MiB raw, 25.4
  75 MiB (25.5 the same), and `-Os` 61 MiB (19 MB with UPX `--best`; `--lzma` is 15.7 MB but starts in 1 s; `--future-defaults=all` was
  larger). The Scala compiler, scalameta, BouncyCastle and the like on the classpath aren't in the image:
  native-image keeps only what is reachable. The subprocess specs (`AcpSubprocess.sonessCommand`: `IntelliJReplaySpec`, `IntellijArms`) launch it instead of the JVM
  when `SONESS_NATIVE` names it (`./sbta shutdown` first: the forked test JVM gets sbt's server's environment); the
  release workflow does that on each architecture's runner before it publishes. What native-image needed, if it fails
  after a dependency change: `-H:+SharedArenaSupport` (Netty frees its buffers with Java 25's shared arenas, and
  without it its event loops die at shutdown, so SIGTERM hangs), `-H:IncludeResources` for the classpath resources the
  code reads (`tool-catalog.json`, `intellij-mcp-tools.json`; add any new one).
- Releases: pushing a `v*` tag runs `release.yml`: the offline suite, then the native executable on a runner of each
  architecture (checked with `IntelliJReplaySpec` against it), then a GitHub release with both and their checksums.
- Smoke test after `stage`: `IntelliJReplaySpec` is the end-to-end check (it launches `Main` against fakes). By hand,
  startup checks each Bedrock model with a chat, so the staged script
  (`target/out/jvm/scala-3.10.1/soness/universal/stage/bin/soness`) needs real Bedrock credentials, or
  `SONESS_BEDROCK_API=mantle SONESS_BEDROCK_ENDPOINT=<an OpenAI-compatible fake>`, and a `TYPESAFE_API_KEY` (Jev
  isn't called at startup). Without a reachable model it exits with "no Bedrock model is available".
- `--debug` is the development build's only (test code, `dev.Debugging`: `soness-dev`, `soness-goal`, and
  `dev.DebugMain`, which the subprocess specs launch for `--debug`); production `Main` takes no arguments and
  installs no recorder, so its `Activity` hooks do nothing. To see what a session does, run `soness-dev --debug` (in
  IntelliJ, `args` in `~/.jetbrains/acp.json`): every ACP message, tool call and Bedrock/Jev exchange, in full, in
  `target/logs/soness-dev-<date-time>.log` (`SONESS_LOG_FILE` names the file instead, as the evals' `SONESS_EVAL_LOG`
  does), and each session as an ATIF trajectory, its tasks embedded as subagents, in
  `target/trajectories/<date-time>-<session8>.json`, rewritten as the session goes on (`trajectory.Trajectories`;
  `SONESS_TRAJECTORIES` names the directory instead). What belongs to no session (startup, `initialize`,
  `session/list`) is only in the debug log. The transcript tools and
  `watch_trajectories` are the development build's too (`dev.Transcripts`, an `Extension` for sessions on a soness
  clone; `TranscriptTools`, `Watch` and `TrajectoryView` in `dev/`), as are self-improvement's and `GoalRun`'s
  evidence; production soness has no transcript tools. An eval run's trajectories (`SONESS_EVAL_LOG`) are in the
  directory of the log's name without `.log` (`AcpSubprocess.debugEnv`). `TrajectoriesSpec` checks the recording.
- Tools for iterating on soness are Scala test code, not scripts: `./sbta "tools <command> …"` (`dev.tools.Tools`, a
  test main; `ToolsSpec` checks them) reads the trajectories and the evals' records:
  - `diagnose <path>`: each task's `Transcript.diagnose` (failures, repeats, course corrections, rewritten replies, time);
  - `summary <label-prefix>`: the parallel-tasks eval's runs by label and task (parts passed, time, Jev and LLM calls);
  - `capture-behavior`, `capture-decisions`, `capture-writings`: fixtures for `LlmBehaviorSpec`, `JevDecisionEvalSpec`
    and `WritingContextEvalSpec`.

  A path is a session's trajectory file or a directory of them (`target/trajectories`, an eval run's
  `target/evals/logs/<label>`). Add a command there rather than a script.
- Production code tells what happens through `Activity` (task start and end, tool calls, model exchanges with their
  requests and responses, ACP messages); the development build's `Trajectories.layer` records it as ATIF, with what
  ATIF has no field for in `extra` (each exchange whole, call and result times, turn metrics, the session's ACP
  messages). A new kind of event is an `Activity.Event`, told where it happens.
- To explore the trajectories in a browser (each task's prompt, outcome, time, steps, calls, tokens; every step, call
  and result with its timeline): `./sbta inspector` (zio-evals' `TrajectoryInspector` on `target/trajectories` and
  `target/evals/logs`, where an eval's are beside its log; `./sbta "Test/runMain com.jamesward.zio_evals.inspector.TrajectoryInspector [--port 8078] <file-or-directory>…"` for others;
  it lists the `.json` files under each path flat, named relative to it), then
  http://127.0.0.1:8078. It listens on loopback only, with no authentication, and serves only the `.json` files under
  the paths it's given.
- The default suite needs no network beyond dependency resolution: the MCP fixture, Bedrock (its OpenAI-compatible
  Mantle API) and Jev are local fakes.

## IntelliJ IDEA's MCP server, headless

The real IDE MCP server runs without the GUI, on its own config and system directories so it doesn't clash with a
running IDE (`idea.properties` with `idea.config.path`, `idea.system.path`, `idea.log.path` under a scratch directory,
and `idea.plugins.path` pointing at the installed plugins):

```bash
IDEA_PROPERTIES=/tmp/ijh/idea.properties idea mcpServer --project=<dir> --port=64562 --invocation-mode=router --allowed-tools='*'
```

It takes 30–60 s to start (project import, indexing) and prints "MCP Server started on port …". Start it on a project
without `.idea`, `.bsp`, `project/` or `target/` left from an earlier run, and from a fresh config directory: otherwise
it stops with "Missing value for the environment key 'project.open.type'". With `--invocation-mode=router` it serves
as IntelliJ serves ACP agents (only `execute_tool`; `*` routes the GUI's 58 tools and 9 plugin-development ones); with
`--invocation-mode=direct` its `tools/list` has every tool's description and schemas. Clients reach it the way ACP
agents do, through `idea stdioMcpServer` with `IJ_MCP_SERVER_PORT` and `IJ_MCP_SERVER_PROJECT_PATH`.

- `src/main/resources/intellij-mcp-tools.json` is the direct-mode `tools/list` (without `execute_tool`) wrapped as
  `{"source": …, "tools": [{name, description, inputSchema, outputSchema}]}`. Regenerate it for a new IntelliJ
  version from a direct-mode server. It holds JetBrains' tool descriptions: check their terms before publishing.
- `IntellijTaskEvalSpec` needs its project open in the IDE: write it with
  `./sbta "Test/runMain com.jamesward.soness.WriteProject <dir>"` and start the server on a copy of it.
- `IntellijEvalSpec` and `IntellijTaskEvalSpec` use the real IDE when `SONESS_IJ_MCP_PORT`, `SONESS_IJ_PROJECT` (the project the server
  opened: a copy of `IntellijEvalSpec.project`) and `SONESS_IJ_IDEA` (the `idea` launcher) are set;
  `SONESS_IJ_SKILL_ROOT` replaces the skill root. With the same variables `IntellijRouterSpec` checks the catalog
  against the router's tools, the rendered commands against the real router, and the mock's output against the real
  one's. Run `./sbta shutdown` after setting them.

## Paid tests

- `LiveE2ESpec` is the live end-to-end check: soness as a subprocess, IntelliJ's captured messages, real Bedrock and
  Jev, every model the agent offers (add models with `SONESS_BEDROCK_MODELS`). It checks the protocol and the answers,
  not speed. It runs when `TYPESAFE_API_KEY`, `AWS_BEARER_TOKEN_BEDROCK` and `BEDROCK_MODEL_ID` are set, costs a few
  calls per model, and falls under the same rules as the evals below.
- `SonessEvalSpec`'s live suite calls Jev and Bedrock. It runs only when `TYPESAFE_API_KEY`,
  `AWS_BEARER_TOKEN_BEDROCK` and `BEDROCK_MODEL_ID` are set; `SONESS_EVAL_SAMPLES` (default 3) sets samples per model.
  Agents may run it (including as part of `testFull`) whenever those variables are set in sbt's environment; no extra
  confirmation is needed. Keep it out of CI. Run `./sbta shutdown` after changing these variables.
- `IntellijTaskEvalSpec` is the measure for orchestration changes: run it before and after with
  `SONESS_EVAL_LABEL` set and `SONESS_EVAL_SAMPLES` of 3 or more, and compare the records in
  `target/evals/intellij-tasks.jsonl` (pass rate, Jev and LLM calls and tokens, latency and its split).
- Strange LLM behavior met in an eval (prose instead of a call, malformed or repeated arguments, runaway output) gets a
  reproducer: capture the exchange from the run's trajectories with `./sbta "tools capture-behavior <path> <name>
  <description> <checks> [--tool T] [--match TEXT] [--no-call] [--observed TEXT]"` into
  `src/test/resources/llm-behaviors/`, add a check to `LlmBehaviorSpec` if none fits, and iterate on the prompt or
  protocol against `testOnly *LlmBehaviorSpec` (seconds, not an eval run; `SONESS_LLM_BEHAVIORS`,
  `SONESS_LLM_BEHAVIOR_SAMPLES`, `SONESS_LLM_BEHAVIOR_MODEL`). It's paid and fails while a behavior persists.
- Fast iteration, cheapest first: offline specs (seconds; `AcpProtocolSpec`, `SessionsSpec`, `LocalToolsSpec`,
  zio-decisions' `AgentLoopSpec` with a mocked Jev); `JevDecisionEvalSpec` and `LlmBehaviorSpec` (real models on
  captured requests, seconds); `IntellijParallelEvalSpec` with `SONESS_PARALLEL_TASKS=katas,easyracer`,
  `SONESS_EASYRACER_SCENARIOS=1,2,4`, `SONESS_EVAL_TURN_MINUTES=5` and a debug log (`SONESS_EVAL_LOG`), about 15
  minutes for 3 samples (the eval gate's quick eval, `Improve.quickEval`); the 11-scenario run only to confirm. After
  each run, `./sbta "tools diagnose target/evals/logs/<label>"` says where it went wrong, and `./sbta "tools summary
  <label>"` compares runs.
- Self-improvement is the development build's, not production's: `Test / stage` stages
  `target/out/jvm/scala-3.10.1/soness/test-stage/bin/soness-dev`, which is soness with the `SelfImprovement` extension
  (`src/test/scala/com/jamesward/soness/dev/`). Production soness (`stage`) ships none of it; the agent offers
  extension points (`Extension`: per-session processes, per-task tools, commands, background tasks) that it uses.
  On any project, the development build's `/restart` (`dev.Restart`) exits the process for the client to start the
  new build, and its sessions are told when `Test / stage` replaces the staged directory they run from.
  On a clone of this repository (a remote naming jamesward/soness or jamesward/jevness), the development build:
  - runs the observer, a process of each session's tree that reads the session's own turns as every task publishes
    them (the session's shared state; no log needed), and records findings of what soness could do better in
    `.soness/findings.jsonl`. It only reads and says nothing in the chat. `SONESS_OBSERVER=false` turns it off;
  - improves itself from them, unasked: each finding starts a background task of the session (one at a time per
    project, `target/improve/.lock`) whose rounds edit this checkout's files directly (and its source dependencies'
    when the cause is theirs), with the session's own tools and the process's trajectories as evidence; `/status` shows
    its tree, `/stop` ends it, messages steer it. It skips the eval gate unless `SONESS_SELF_IMPROVE_EVAL=true`, runs
    `SONESS_SELF_IMPROVE_ROUNDS` rounds (default 1); `SONESS_SELF_IMPROVE=false` turns it off. `self_improve` starts a
    run on request (all the findings). A round's change is judged by three gates (`Improve.Local`); a rejected round's
    edits stay in the files, its verdict saying why:
    1. it changes code, not only comments, and adds a test;
    2. the offline `testFull` passes (through this checkout's own sbt server);
    3. the quick eval (`Improve.quickEval`) doesn't regress against the baseline (unless `eval` is false). It runs
       through this checkout's sbt server too, its settings in `target/eval.env` for that run (build.sbt adds them
       to `Test / envVars`), so the server needs the eval's credentials.
    Each round's request, change, outputs and verdict are in `target/improve/`. Everything works on the files live,
    in place: no copies, worktrees or branches, nothing set aside, put back or reverted. A round's change is its own
    task's edits, read from the project's event log (`FileChanged`), so others' edits to the same files meanwhile
    aren't counted as its.
- A goal, then soness improving itself from how it went (`com.jamesward.soness.dev.GoalRun`, no editor):
  `./sbta Test/stage`, then `target/out/jvm/scala-3.10.1/soness/test-stage/bin/soness-goal [--project <dir>]
  [--rounds <n>] [--no-improve] [--eval] [--allow] <goal…>`. soness runs in that process (its ACP agent driven in
  memory: soness's own file tools and the project's `.mcp.json` servers; permission requests refused unless
  `--allow`) and works on the goal in the project (default: the current directory). The goal's turn is read back
  from the goal session's trajectory (in `target/trajectories`) with its telemetry (wall, decision-model and LLM requests,
  time and tokens, tool time, how much ran at once, failures, repeats), and the decision model judges whether the
  goal was done. Then each round prompts soness on this project (and its source dependencies) to make the one change
  that best serves, in order: the goal accomplished, alignment with DESIGN.md, token efficiency, time efficiency;
  `Improve.Local`'s gates judge it as they do self-improvement's. The rounds work on the files as the goal left
  them (finished or not), building on its edits; the goal's change is recorded in `goal.patch` from its edits in the
  event log. Run it outside sbt (`Test/runMain` would hold the
  sbt server the gates and the round's build use). Its record (goal, telemetry, transcript, each round's verdict) is
  in `target/goal-runs/<stamp>/`; the changes take effect once soness is staged again. `GoalRunSpec` checks it.
- Concurrent work is the norm, not a mode: there's no setting that turns coordination off, and its cost is
  accepted. Coordination between concurrent tasks is push-based: the project's event log is the bus (`Workspace.follow`,
  zio-decisions' `Notices`), loops' interests are what their calls name, and an edit from a stale read fails fast
  (`Workspace.Stale`). To measure it: `NoticeJudgeEvalSpec` (seconds, the judgment alone) and
  `CoordinationEvalSpec` (two sessions on one file; only with `SONESS_EVAL_COORDINATION=true`, a few minutes a
  sample; records in
  `target/evals/coordination.jsonl`). Both need only a decision model's key and a writer (OpenAI and Kiro do).
- Kiro's writing latency: `KiroLatencySpec` (only with
  `SONESS_EVAL_KIRO_LATENCY=true`, about 2 minutes; `SONESS_KIRO_ARMS`, default `opus,sonnet,haiku,opus-low`) measures
  Kiro's spin-up (launch, `initialize`, `session/new`, `set_mode`) and small and large writings per model and effort.
- What the writer's prompts carry (`WritingPrompts`: no agent instructions; the last 2 steps' results to 20,000
  characters, older ones to 4,000) was chosen with `WritingContextEvalSpec`: real writings
  (`./sbta "tools capture-writings target/writings/writings.jsonl <path>…"`; they hold the run's code,
  so they stay out of git) replayed through Kiro whole and with parts cut, each answer judged by the decision model
  (`full2`, the whole prompt again, is the noise). Only with `SONESS_EVAL_WRITING_CONTEXT=true`, about 30 minutes;
  records in `target/evals/writing-context.jsonl`.
- File tasks outside the sources (logs, build output, test reports) are the file tools' (`list_directory`, `read_file`'s
  `tail`, `search_text`'s `count`), not the shell's: `FileToolsEvalSpec` (only with `SONESS_EVAL_FILE_TOOLS=true`, a few
  minutes; records in `target/evals/file-tools.jsonl`) checks each task's answer and counts the shell calls it made.
- A live failure is a real result: report the verdicts and each model's latency and token numbers rather than treating
  it as noise or a reason to skip validation.
