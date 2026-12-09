package com.jamesward.soness.dev.tools

import com.jamesward.soness.LlmBehaviorSpec
import com.jamesward.soness.dev.TrajectoryView
import com.jamesward.zio_evals.atif.AtifJson.given
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.schema.{Schema, derived}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

/**
 * One Bedrock exchange from trajectories as an LLM behavior fixture, `src/test/resources/llm-behaviors/<name>.json`, for
 * `LlmBehaviorSpec` to replay: the model, the request as sent (system prompt, user messages, inference config, the tool
 * and its schema), what the model answered, and the checks the replay must pass. Of the argument-writing exchanges (a
 * forced call of `--tool`, if given) whose messages contain `--match` and whose answer contains `--observed` (if
 * given; with `--no-call`, only those where the model didn't call the tool), the last, or the first with `--first`.
 */
object CaptureBehavior:

  // Bedrock's Converse request and response, as zio-bedrock records them (on Mantle too): only what a fixture holds
  final case class Text(text: Option[String] = None) derives Schema
  final case class Message(role: String, content: List[Text] = Nil) derives Schema
  final case class Inference(maxTokens: Option[Int] = None, temperature: Option[Double] = None) derives Schema
  final case class InputSchema(json: Json.Obj) derives Schema
  final case class Spec(name: String, description: Option[String] = None, inputSchema: InputSchema) derives Schema
  final case class Tool(toolSpec: Spec) derives Schema
  final case class ToolConfig(tools: List[Tool] = Nil) derives Schema
  final case class Request(system: List[Text] = Nil, messages: List[Message] = Nil, inferenceConfig: Option[Inference] = None,
      toolConfig: Option[ToolConfig] = None) derives Schema
  final case class Answer(content: List[Json] = Nil) derives Schema
  final case class Output(message: Option[Answer] = None) derives Schema
  final case class Response(output: Option[Output] = None) derives Schema

  final case class Options(tool: Option[String] = None, matching: Option[String] = None, observed: Option[String] = None,
      first: Boolean = false, noCall: Boolean = false)

  def run(args: List[String]): Task[String] =
    def parse(rest: List[String], o: Options, positional: List[String]): Either[String, (Options, List[String])] = rest match
      case "--tool" :: t :: more     => parse(more, o.copy(tool = Some(t)), positional)
      case "--match" :: t :: more    => parse(more, o.copy(matching = Some(t)), positional)
      case "--observed" :: t :: more => parse(more, o.copy(observed = Some(t)), positional)
      case "--first" :: more         => parse(more, o.copy(first = true), positional)
      case "--no-call" :: more       => parse(more, o.copy(noCall = true), positional)
      case flag :: _ if flag.startsWith("--") => Left(s"unknown option $flag\n${Tools.Usage}")
      case p :: more                 => parse(more, o, positional :+ p)
      case Nil                       => Right((o, positional))
    ZIO.fromEither(parse(args, Options(), Nil)).mapError(IllegalArgumentException(_)).flatMap:
      case (options, List(path, name, description, checks)) =>
        for
          files    <- Tools.files(List(Path.of(path)))
          found    <- ZIO.foreach(files)(f => TrajectoryView.exchanges(f).flatMap(es =>
                        ZIO.fromEither(traverse(es.filter(_.kind == "bedrock"))(e =>
                          for
                            request  <- Tools.as[Request](e.request, "a Bedrock request")
                            response <- e.response.fold(Right(Response()))(Tools.as[Response](_, "a Bedrock response"))
                          yield (e.model, request, response))).mapError(m => IllegalArgumentException(s"$f: $m"))))
          matching  = found.flatten.flatMap((model, request, response) => fixture(name, description, checks.split(',').toList, options,
                        model, request, response))
          chosen   <- ZIO.fromOption(if options.first then matching.headOption else matching.lastOption)
                        .orElseFail(IllegalArgumentException("no matching exchange"))
          out       = Path.of("src/test/resources/llm-behaviors", s"$name.json")
          _        <- ZIO.attemptBlocking(Files.writeString(out, chosen.toJsonPretty + "\n", UTF_8))
        yield s"wrote $out: ${chosen.model}, ${chosen.request.tool.name}, ${chosen.request.messages.map(_.length).sum} prompt chars"
      case _ => ZIO.fail(IllegalArgumentException(Tools.Usage))

  /** The exchange as a fixture, when it's an argument writing `options` select. */
  def fixture(name: String, description: String, checks: List[String], options: Options, model: String, request: Request,
      response: Response): Option[LlmBehaviorSpec.Fixture] =
    def text(blocks: List[Text]) = blocks.flatMap(_.text).mkString
    val observed = response.output.flatMap(_.message).fold(Nil)(_.content)
    val called = observed.exists(_.asObject.exists(_.contains("toolUse")))
    for
      spec <- request.toolConfig.flatMap(_.tools.headOption).map(_.toolSpec)
      if options.tool.forall(_ == spec.name)
      if options.matching.forall(m => request.messages.exists(msg => text(msg.content).contains(m)))
      if !(options.noCall && called)
      if options.observed.forall(o => Json.Arr(observed*).toJson.contains(o))
    yield LlmBehaviorSpec.Fixture(name, description, model, checks,
      LlmBehaviorSpec.Captured(text(request.system), request.messages.filter(_.role == "user").map(m => text(m.content)),
        request.inferenceConfig.flatMap(_.maxTokens), request.inferenceConfig.flatMap(_.temperature),
        LlmBehaviorSpec.ToolSpec(spec.name, spec.description.getOrElse(""), spec.inputSchema.json)),
      Some(Json.Arr(observed*)))

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
