package chimp.server

import chimp.protocol.*
import io.circe.syntax.*
import io.circe.{parser, Codec, Json}
import org.scalatest.Assertion
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers
import sttp.monad.syntax.*
import sttp.tapir.Schema

import java.net.URI
import java.util.concurrent.atomic.AtomicBoolean
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import scala.concurrent.Future

/** Input-required outcomes over Streamable HTTP, where an error with its own HTTP status must not hide in a 200 event stream; and the wait
  * for the handler's first message, which decides between a plain JSON error and an event stream.
  */
trait McpServerInputRequiredHttpTests[F[_]] extends AsyncFlatSpec with Matchers:
  this: ToFuture[F] =>

  /** Serves `server` on a streaming HTTP endpoint and runs the blocking `test` with the endpoint's URI. */
  protected def withStreamingHttpEndpoint(server: StreamingMcpServer[F])(test: URI => Assertion): Future[Assertion]

  private case class NoInput() derives Codec, Schema

  private val sampling = InputRequired.sample(
    CreateMessageParams(List(SamplingMessage(Role.User, ToolContent.Text(text = "Capital of France?"))), maxTokens = 10)
  )

  private val inputRequiredServer: StreamingMcpServer[F] =
    StreamingMcpServer[F]()
      .addTool(
        tool("ask")
          .input[NoInput]
          .serverLogicWithContext[F]((_, ctx, _) =>
            monad.unit(ctx.request.samplingResult("q").fold(InputRequired("q" -> sampling))(_ => ToolResult.text("answered")))
          )
      )
      .addStreamingTool(
        tool("progress_then_ask")
          .input[NoInput]
          .streamingServerLogic[F]((_, ctx, _) => ctx.reportProgress(50, Some(100)).map(_ => InputRequired("q" -> sampling)))
      )
      .addTool(
        tool("slow")
          .input[NoInput]
          .serverLogic[F]((_, _) =>
            sleep(slowToolMillis).map: _ =>
              slowToolFinished.set(true)
              ToolResult.text("slow done")
          )
      )
      .addTool(
        tool("fail")
          .input[NoInput]
          .serverLogic[F]((_, _) => monad.eval[ToolResult[NoStructuredOutput] | InputRequired](throw new RuntimeException("tool failed")))
      )

  // longer than the transport's wait for the first message
  private val slowToolMillis = 3000L
  private val slowToolFinished = AtomicBoolean(false)

  private val httpClient = HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).build()

  private def callTool(uri: URI, name: String, capabilities: Json): HttpResponse[String] =
    httpClient.send(toolCallRequest(uri, name, capabilities), HttpResponse.BodyHandlers.ofString())

  private def toolCallRequest(uri: URI, name: String, capabilities: Json): HttpRequest =
    val meta = Json.obj(
      ProtocolMeta.ProtocolVersionKey -> "2026-07-28".asJson,
      ProtocolMeta.ClientCapabilities -> capabilities,
      "progressToken" -> "p".asJson
    )
    val body = Json.obj(
      "jsonrpc" -> "2.0".asJson,
      "id" -> 1.asJson,
      "method" -> "tools/call".asJson,
      "params" -> Json.obj("name" -> name.asJson, "arguments" -> Json.obj(), "_meta" -> meta)
    )
    HttpRequest
      .newBuilder(uri)
      .header("Content-Type", "application/json")
      .header("Accept", "application/json, text/event-stream")
      .header(ProtocolMeta.ProtocolVersionHeader, "2026-07-28")
      .header("Mcp-Method", "tools/call")
      .header("Mcp-Name", name)
      .POST(HttpRequest.BodyPublishers.ofString(body.noSpaces))
      .build()

  private def contentType(response: HttpResponse[String]): String = response.headers().firstValue("Content-Type").orElse("")

  private def events(response: HttpResponse[String]): List[Json] = events(response.body())

  private def events(body: String): List[Json] =
    body.linesIterator.collect { case s"data:$data" => parser.parse(data.trim).toOption }.flatten.toList

  "a streaming HTTP server" should "send an input-required result on the event stream" in:
    withStreamingHttpEndpoint(inputRequiredServer): uri =>
      val response = callTool(uri, "ask", Json.obj("sampling" -> Json.obj()))
      response.statusCode() shouldBe 200
      contentType(response) should include("text/event-stream")
      val result = events(response).flatMap(_.hcursor.downField("result").focus)
      result.map(_.hcursor.get[String]("resultType")) shouldBe List(Right("input_required"))
      result.map(_.hcursor.downField("inputRequests").downField("q").get[String]("method")) shouldBe List(Right("sampling/createMessage"))

  it should "answer an input request the client has no capability for with a plain JSON -32021 and HTTP 400" in:
    withStreamingHttpEndpoint(inputRequiredServer): uri =>
      val response = callTool(uri, "ask", Json.obj())
      response.statusCode() shouldBe 400
      contentType(response) should include("application/json")
      val error = parser.parse(response.body()).toOption.flatMap(_.hcursor.downField("error").focus)
      error.flatMap(_.hcursor.get[Int]("code").toOption) shouldBe Some(JSONRPCErrorCodes.MissingRequiredClientCapability.code)
      error.flatMap(_.hcursor.downField("data").downField("requiredCapabilities").focus) shouldBe Some(Json.obj("sampling" -> Json.obj()))

  it should "end an event stream which already carries a message with the -32021" in:
    withStreamingHttpEndpoint(inputRequiredServer): uri =>
      val response = callTool(uri, "progress_then_ask", Json.obj())
      response.statusCode() shouldBe 200
      val messages = events(response)
      messages.map(_.hcursor.get[String]("method").toOption) shouldBe List(Some("notifications/progress"), None)
      messages.lastOption.flatMap(_.hcursor.downField("error").get[Int]("code").toOption) shouldBe
        Some(JSONRPCErrorCodes.MissingRequiredClientCapability.code)

  it should "open the event stream before a slow handler ends, when it sends no message" in:
    withStreamingHttpEndpoint(inputRequiredServer): uri =>
      slowToolFinished.set(false)
      val response = httpClient.send(toolCallRequest(uri, "slow", Json.obj()), HttpResponse.BodyHandlers.ofInputStream())
      val finishedBeforeHeaders = slowToolFinished.get()
      val body = String(response.body().readAllBytes(), StandardCharsets.UTF_8)
      finishedBeforeHeaders shouldBe false
      response.statusCode() shouldBe 200
      response.headers().firstValue("Content-Type").orElse("") should include("text/event-stream")
      val text = events(body).flatMap(_.hcursor.downField("result").downField("content").downArray.get[String]("text").toOption)
      text shouldBe List("slow done")

  it should "answer a failed handler with a -32603 error" in:
    withStreamingHttpEndpoint(inputRequiredServer): uri =>
      val response = callTool(uri, "fail", Json.obj())
      response.statusCode() shouldBe 200
      events(response).map(_.hcursor.downField("error").get[Int]("code").toOption) shouldBe
        List(Some(JSONRPCErrorCodes.InternalError.code))
