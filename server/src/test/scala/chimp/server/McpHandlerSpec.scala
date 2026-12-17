package chimp.server

import chimp.protocol.*
import chimp.protocol.JSONRPCMessage.given
import io.circe.*
import io.circe.parser.*
import io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import sttp.model.Header
import sttp.monad.{IdentityMonad, MonadError}
import sttp.shared.Identity
import sttp.tapir.Schema

class McpHandlerSpec extends AnyFlatSpec with Matchers:
  import JSONRPCMessage.*
  import chimp.protocol.JSONRPCErrorCodes.*

  case class EchoInput(message: String) derives Schema, Codec
  case class AddInput(a: Int, b: Int) derives Schema, Codec
  case class SumOutput(sum: Int) derives Schema, Codec

  val echoTool = tool("echo")
    .description("Echoes the input message.")
    .input[EchoInput]
    .handle(in => ToolResult.text(in.message))

  val addTool = tool("add")
    .description("Adds two numbers.")
    .input[AddInput]
    .handle(in => ToolResult.text((in.a + in.b).toString))

  val errorTool = tool("fail")
    .description("Always fails.")
    .input[EchoInput]
    .handle(_ => ToolResult.error("Intentional failure"))

  private val headerEchoTool = tool("headerEcho")
    .description("Echoes the header value if present.")
    .input[EchoInput]
    .handleWithHeaders { (_, headers) =>
      if headers.isEmpty then ToolResult.text("no header")
      else
        ToolResult.text(
          headers
            .map(header => s"header name: ${header.name}, header value: ${header.value}")
            .mkString(", ")
        )
    }

  private val handler = McpHandler(McpServer(tools = List(echoTool, addTool, errorTool, headerEchoTool)))

  private val textResource = resource("test://text")
    .name("text")
    .mimeType("text/plain")
    .handle(() => Right(List(ResourceContents.Text(uri = "test://text", text = "hello text", mimeType = Some("text/plain")))))

  private val itemTemplate = resourceTemplate("test://item/{id}")
    .name("item")
    .handle((vars, uri) => Right(List(ResourceContents.Text(uri = uri, text = s"item ${vars("id")}"))))

  private val greetPrompt = prompt("greet")
    .description("Greets by name")
    .argument("name", required = true)
    .handle(args =>
      GetPromptResult(messages = List(PromptMessage(Role.User, ToolContent.Text(text = s"Hello ${args.getOrElse("name", "?")}"))))
    )

  private val levelRef = new java.util.concurrent.atomic.AtomicReference(Option.empty[LoggingLevel])

  private val featuresServer = McpServer[Identity](name = "Features")
    .addResource(textResource)
    .addResourceTemplate(itemTemplate)
    .addPrompt(greetPrompt)
    .withCompletion((_, _, _) => Completion(values = List("Alice", "Bob")))
    .withLoggingLevel(level => levelRef.set(Some(level)))

  private val featuresHandler = McpHandler(featuresServer)

  def parseJson(str: String): Json = parse(str).getOrElse(throw new RuntimeException("Invalid JSON"))

  given MonadError[Identity] = IdentityMonad

  private def extractJsonFromResponse(response: McpResponse): Json = response match
    case McpResponse.JsonResponse(json)  => json
    case McpResponse.JsonError(_, json)  => json
    case McpResponse.EmptyAcceptResponse => fail("Expected a body but got EmptyAcceptResponse")

  "McpHandler" should "respond to initialize" in:
    val req: JSONRPCMessage = Request(method = "initialize", id = RequestId("1"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[InitializeResult].getOrElse(fail("Failed to decode result"))
        resultObj.protocolVersion shouldBe "2025-11-25"
        resultObj.serverInfo.name should include("Chimp MCP server")
      case _ => fail("Expected Response")

    // nulls should be dropped
    respJson.hcursor.downField("result").downField("instructions").focus shouldBe None

  it should "respond to server/discover with supported versions, capabilities and identity" in:
    val req: JSONRPCMessage = Request(method = "server/discover", id = RequestId("d"))
    val respJson = extractJsonFromResponse(handler.handleJsonRpc(req.asJson, Seq.empty))
    respJson.as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Response(_, _, result) =>
        val discover = result.as[DiscoverResult].getOrElse(fail("Failed to decode DiscoverResult"))
        discover.supportedVersions should contain("2026-07-28")
        discover.capabilities.tools.isDefined shouldBe true
        discover.resultType shouldBe ResultType.Complete
        discover._meta.flatMap(_.get(ProtocolMeta.ServerInfo)).isDefined shouldBe true
      case _ => fail("Expected Response")

  it should "reject a request declaring an unsupported protocol version with -32022" in:
    val params = Json.obj("_meta" -> Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("1900-01-01")))
    val req: JSONRPCMessage = Request(method = "tools/list", params = Some(params), id = RequestId("v"))
    val response = handler.handleJsonRpc(req.asJson, Seq.empty)
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, _, err) =>
        err.code shouldBe JSONRPCErrorCodes.UnsupportedProtocolVersion.code
        err.data.flatMap(_.hcursor.downField("supported").as[List[String]].toOption).getOrElse(Nil) should contain("2026-07-28")
      case _ => fail("Expected Error")

  it should "process a request declaring a supported modern protocol version" in:
    val params = Json.obj(
      "_meta" -> Json.obj(
        ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"),
        ProtocolMeta.ClientCapabilities -> Json.obj()
      )
    )
    val req: JSONRPCMessage = Request(method = "tools/list", params = Some(params), id = RequestId("m"))
    val respJson = extractJsonFromResponse(handler.handleJsonRpc(req.asJson, Seq.empty))
    respJson.as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Response(_, _, result) => result.as[ListToolsResponse].isRight shouldBe true
      case _                      => fail("Expected Response")

  it should "reject a modern request whose _meta omits clientCapabilities with -32602 and HTTP 400" in:
    val params = Json.obj("_meta" -> Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28")))
    val req: JSONRPCMessage = Request(method = "tools/list", params = Some(params), id = RequestId("mc"))
    val response = handler.handleJsonRpc(req.asJson, Seq.empty)
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, _, err) => err.code shouldBe JSONRPCErrorCodes.InvalidParams.code
      case _                => fail("Expected Error")

  it should "reject a modern request with a header/_meta version mismatch with -32020 and HTTP 400" in:
    val params = Json.obj(
      "_meta" -> Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"), ProtocolMeta.ClientCapabilities -> Json.obj())
    )
    val req: JSONRPCMessage = Request(method = "tools/list", params = Some(params), id = RequestId("hm"))
    val response = handler.handleJsonRpc(req.asJson, Seq(Header(ProtocolMeta.ProtocolVersionHeader, "2025-11-25")))
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, _, err) => err.code shouldBe JSONRPCErrorCodes.HeaderMismatch.code
      case _                => fail("Expected Error")

  it should "reject a modern removed method (initialize) with -32601 and HTTP 404" in:
    val params = Json.obj(
      "_meta" -> Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"), ProtocolMeta.ClientCapabilities -> Json.obj())
    )
    val req: JSONRPCMessage = Request(method = "initialize", params = Some(params), id = RequestId("ri"))
    val response = handler.handleJsonRpc(req.asJson, Seq.empty)
    response.statusCode shouldBe sttp.model.StatusCode.NotFound
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, _, err) => err.code shouldBe JSONRPCErrorCodes.MethodNotFound.code
      case _                => fail("Expected Error")

  // SEP-2243 standard request headers, checked only over HTTP (a Host header is present)
  private val headersHandler = McpHandler(featuresServer.addTool(echoTool))
  private val modernMeta =
    "_meta" -> Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"), ProtocolMeta.ClientCapabilities -> Json.obj())

  private def modernHttpCall(method: String, params: Json, extraHeaders: (String, String)*): McpResponse =
    val req: JSONRPCMessage = Request(method = method, params = Some(params.deepMerge(Json.obj(modernMeta))), id = RequestId("h"))
    val headers = Header("Host", "localhost") +: Header(ProtocolMeta.ProtocolVersionHeader, "2026-07-28") +: extraHeaders.map(Header(_, _))
    headersHandler.handleJsonRpc(req.asJson, headers)

  private def shouldBeHeaderMismatch(response: McpResponse): org.scalatest.Assertion =
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, _, err) => err.code shouldBe JSONRPCErrorCodes.HeaderMismatch.code
      case other            => fail(s"Expected Error, got $other")

  private val nameShapedCalls = List(
    ("tools/call", Json.obj("name" -> Json.fromString("echo"), "arguments" -> Json.obj("message" -> Json.fromString("hi"))), "echo"),
    ("prompts/get", Json.obj("name" -> Json.fromString("greet"), "arguments" -> Json.obj("name" -> Json.fromString("Ann"))), "greet"),
    ("resources/read", Json.obj("uri" -> Json.fromString("test://text")), "test://text")
  )

  it should "reject a modern HTTP request with a missing or mismatched Mcp-Method header with -32020 and HTTP 400" in:
    shouldBeHeaderMismatch(modernHttpCall("tools/list", Json.obj()))
    shouldBeHeaderMismatch(modernHttpCall("tools/list", Json.obj(), "Mcp-Method" -> "prompts/list"))
    shouldBeHeaderMismatch(modernHttpCall("tools/list", Json.obj(), "Mcp-Method" -> "TOOLS/LIST"))

  it should "reject a modern HTTP request with a missing or mismatched Mcp-Name header with -32020 and HTTP 400" in:
    for (method, params, _) <- nameShapedCalls do
      withClue(method):
        shouldBeHeaderMismatch(modernHttpCall(method, params, "Mcp-Method" -> method))
        shouldBeHeaderMismatch(modernHttpCall(method, params, "Mcp-Method" -> method, "Mcp-Name" -> "wrong"))

  it should "serve a modern HTTP request whose Mcp-Method and Mcp-Name headers match the body (whitespace ignored)" in:
    for (method, params, name) <- nameShapedCalls do
      val response = modernHttpCall(method, params, "mcp-method" -> method, "MCP-NAME" -> s"  $name  ")
      withClue(method):
        response.statusCode shouldBe sttp.model.StatusCode.Ok
        extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) shouldBe a[Response]

  it should "decode a Base64 sentinel Mcp-Name before comparing it, and reject a malformed one with -32020" in:
    val params = Json.obj("name" -> Json.fromString("echo"), "arguments" -> Json.obj("message" -> Json.fromString("hi")))
    val encoded = "=?base64?ZWNobw==?="
    modernHttpCall("tools/call", params, "Mcp-Method" -> "tools/call", "Mcp-Name" -> encoded).statusCode shouldBe sttp.model.StatusCode.Ok
    shouldBeHeaderMismatch(modernHttpCall("tools/call", params, "Mcp-Method" -> "tools/call", "Mcp-Name" -> "=?base64?ZWNobw?="))
    shouldBeHeaderMismatch(modernHttpCall("tools/call", params, "Mcp-Method" -> "tools/call", "Mcp-Name" -> "=?base64?d3Jvbmc=?="))

  case class RegionInput(region: String, limit: Option[Int], dryRun: Option[Boolean]) derives Schema, Codec

  private val regionTool = tool("region")
    .input[RegionInput]
    .withMcpHeader("region", "Region")
    .withMcpHeader("limit", "Limit")
    .withMcpHeader("dryRun", "Dry-Run")
    .handle(in => ToolResult.text(in.region))
  private val customHeadersHandler = McpHandler(McpServer(tools = List(regionTool)))

  private def regionCall(arguments: Json, headers: (String, String)*): McpResponse =
    val params = Json.obj("name" -> Json.fromString("region"), "arguments" -> arguments).deepMerge(Json.obj(modernMeta))
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("c"))
    val standard = Seq("Host" -> "localhost", ProtocolMeta.ProtocolVersionHeader -> "2026-07-28", "Mcp-Method" -> "tools/call")
    customHeadersHandler.handleJsonRpc(req.asJson, (standard ++ (("Mcp-Name" -> "region") +: headers)).map(Header(_, _)))

  private def shouldBeServed(response: McpResponse): org.scalatest.Assertion =
    response.statusCode shouldBe sttp.model.StatusCode.Ok
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) shouldBe a[Response]

  it should "serve a tools/call whose Mcp-Param headers match the arguments" in:
    val arguments = Json.obj("region" -> Json.fromString("us-west1"), "limit" -> Json.fromInt(42), "dryRun" -> Json.True)
    shouldBeServed(regionCall(arguments, "mcp-param-region" -> " us-west1 ", "Mcp-Param-Limit" -> "42.0", "MCP-PARAM-DRY-RUN" -> "true"))
    shouldBeServed(
      regionCall(arguments, "Mcp-Param-Region" -> "=?base64?dXMtd2VzdDE=?=", "Mcp-Param-Limit" -> "42", "Mcp-Param-Dry-Run" -> "true")
    )

  it should "expect no Mcp-Param header for a null or absent argument, and ignore unknown Mcp-Param headers" in:
    shouldBeServed(regionCall(Json.obj("region" -> Json.fromString("eu"), "limit" -> Json.Null), "Mcp-Param-Region" -> "eu"))
    shouldBeServed(regionCall(Json.obj("region" -> Json.fromString("eu")), "Mcp-Param-Region" -> "eu", "Mcp-Param-Other" -> "x"))

  it should "reject a tools/call whose Mcp-Param headers are missing, malformed or do not match the arguments with -32020" in:
    val arguments = Json.obj("region" -> Json.fromString("Hello"), "limit" -> Json.fromInt(42))
    val matching = List("Mcp-Param-Region" -> "Hello", "Mcp-Param-Limit" -> "42")
    shouldBeServed(regionCall(arguments, matching*))
    shouldBeHeaderMismatch(regionCall(arguments, "Mcp-Param-Limit" -> "42"))
    shouldBeHeaderMismatch(regionCall(arguments, "Mcp-Param-Region" -> "hello", "Mcp-Param-Limit" -> "42"))
    shouldBeHeaderMismatch(regionCall(arguments, "Mcp-Param-Region" -> "Hello", "Mcp-Param-Limit" -> "43"))
    shouldBeHeaderMismatch(regionCall(arguments, "Mcp-Param-Region" -> "=?base64?SGVsbG8?=", "Mcp-Param-Limit" -> "42"))
    shouldBeHeaderMismatch(regionCall(arguments, "Mcp-Param-Region" -> "=?base64?SGVs!!!bG8=?=", "Mcp-Param-Limit" -> "42"))
    shouldBeHeaderMismatch(regionCall(arguments, "Mcp-Param-Region" -> "SGVsbG8=", "Mcp-Param-Limit" -> "42"))
    shouldBeHeaderMismatch(regionCall(arguments, matching :+ ("Mcp-Param-Dry-Run" -> "true")*))

  it should "not check Mcp-Param headers on a legacy request or a modern request without HTTP" in:
    val params = Json.obj("name" -> Json.fromString("region"), "arguments" -> Json.obj("region" -> Json.fromString("eu")))
    val legacy: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("l"))
    shouldBeServed(customHeadersHandler.handleJsonRpc(legacy.asJson, Seq(Header("Host", "localhost"), Header("Mcp-Param-Region", "x"))))
    val stdio: JSONRPCMessage = Request(method = "tools/call", params = Some(params.deepMerge(Json.obj(modernMeta))), id = RequestId("s"))
    shouldBeServed(customHeadersHandler.handleJsonRpc(stdio.asJson, Seq.empty))

  it should "serve a classic initialize with no modern protocol version rather than rejecting it with -32022" in:
    val req: JSONRPCMessage = Request(method = "initialize", id = RequestId("legacy-init"))
    val respJson = extractJsonFromResponse(handler.handleJsonRpc(req.asJson, Seq.empty))
    respJson.as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Response(_, _, result) => result.as[InitializeResult].isRight shouldBe true
      case other                  => fail(s"expected InitializeResult, got $other")

  it should "treat a request whose _meta omits the protocol version as legacy (no -32022)" in:
    val params = Json.obj("_meta" -> Json.obj("progressToken" -> Json.fromString("p")))
    val req: JSONRPCMessage = Request(method = "tools/list", params = Some(params), id = RequestId("legacy-call"))
    val respJson = extractJsonFromResponse(handler.handleJsonRpc(req.asJson, Seq.empty))
    respJson.as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Response(_, _, result) => result.as[ListToolsResponse].isRight shouldBe true
      case other                  => fail(s"expected ListToolsResponse, got $other")

  it should "serve a legacy client that stamps a legacy protocol version into _meta (initialize, ping, tools/list)" in:
    val params = Json.obj("_meta" -> Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2025-11-25")))
    for method <- List("initialize", "ping", "tools/list") do
      val req: JSONRPCMessage = Request(method = method, params = Some(params), id = RequestId(s"legacy-meta-$method"))
      val response = handler.handleJsonRpc(req.asJson, Seq.empty)
      withClue(method):
        response.statusCode shouldBe sttp.model.StatusCode.Ok
        extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) shouldBe a[Response]

  it should "list available tools" in:
    val req: JSONRPCMessage = Request(method = "tools/list", id = RequestId("2"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[ListToolsResponse].getOrElse(fail("Failed to decode result"))
        resultObj.tools.map(_.name).toSet shouldBe Set("echo", "add", "fail", "headerEcho")
      case _ => fail("Expected Response")

  it should "call a tool successfully (echo)" in:
    val params = Json.obj(
      "name" -> Json.fromString("echo"),
      "arguments" -> Json.obj("message" -> Json.fromString("hello"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("3"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.isError shouldBe false
        resultObj.content should have length 1
        resultObj.content.head shouldBe ToolContent.Text("text", "hello")
      case _ => fail("Expected Response")

  it should "call a tool successfully (add)" in:
    val params = Json.obj(
      "name" -> Json.fromString("add"),
      "arguments" -> Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(3))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("4"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.isError shouldBe false
        resultObj.content.head shouldBe ToolContent.Text("text", "5")
      case _ => fail("Expected Response")

  it should "accept notifications and return EmptyAcceptResponse" in:
    val req: JSONRPCMessage = Notification(method = "notifications/initialized")
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    response shouldBe McpResponse.EmptyAcceptResponse

  it should "accept different notification types and return EmptyAcceptResponse" in:
    val req: JSONRPCMessage = Notification(method = "notifications/tools/list_changed")
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    response shouldBe McpResponse.EmptyAcceptResponse

  it should "return an error for unknown tool" in:
    val params = Json.obj(
      "name" -> Json.fromString("unknown"),
      "arguments" -> Json.obj("foo" -> Json.fromString("bar"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("5"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Expected error response"))

    resp match
      case Error(_, _, error) =>
        error.code shouldBe MethodNotFound.code
        error.message should include("Unknown tool")
      case _ => fail("Expected Error")

  it should "return an error for invalid arguments" in:
    val params = Json.obj(
      "name" -> Json.fromString("add"),
      "arguments" -> Json.obj("a" -> Json.fromString("notAnInt"), "b" -> Json.fromInt(3))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("6"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Expected error response"))

    resp match
      case Error(_, _, error) =>
        error.code shouldBe InvalidParams.code
        error.message should include("Invalid arguments")
      case _ => fail("Expected Error")

  it should "return an error when required fields are missing (no arguments object)" in:
    val params = Json.obj(
      "name" -> Json.fromString("add")
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("7"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Expected error response"))

    resp match
      case Error(_, _, error) =>
        error.code shouldBe InvalidParams.code
        error.message should include("Invalid arguments")
      case _ => fail("Expected Error")

  it should "return an error for missing tool name" in:
    val params = Json.obj(
      // missing 'name'
      "arguments" -> Json.obj("message" -> Json.fromString("hello"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("8"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Expected error response"))

    resp match
      case Error(_, _, error) =>
        error.code shouldBe InvalidParams.code
        error.message should include("Missing tool name")
      case _ => fail("Expected Error")

  it should "return an error for tool logic failure" in:
    val params = Json.obj(
      "name" -> Json.fromString("fail"),
      "arguments" -> Json.obj("message" -> Json.fromString("test"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("9"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.isError shouldBe true
        resultObj.content.head shouldBe ToolContent.Text("text", "Intentional failure")
      case _ => fail("Expected Response")

  it should "return an error for unknown method" in:
    val req: JSONRPCMessage = Request(method = "not/a/real/method", id = RequestId("10"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Expected error response"))

    resp match
      case Error(_, _, error) =>
        error.code shouldBe MethodNotFound.code
        error.message should include("Unknown method")
      case _ => fail("Expected Error")

  it should "call a tool with a header and receive the header's value in the response" in:
    val params = Json.obj(
      "name" -> Json.fromString("headerEcho"),
      "arguments" -> Json.obj("message" -> Json.fromString("irrelevant"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("header1"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq(Header("header-name", "my-secret-header")))
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.isError shouldBe false
        resultObj.content.head shouldBe ToolContent.Text("text", "header name: header-name, header value: my-secret-header")
      case _ => fail("Expected Response")

  it should "call a tool with a header and receive multiple header's values in the response" in:
    val params = Json.obj(
      "name" -> Json.fromString("headerEcho"),
      "arguments" -> Json.obj("message" -> Json.fromString("irrelevant"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("header1"))
    val json = req.asJson
    // When
    val response =
      handler.handleJsonRpc(json, Seq(Header("header-name", "my-secret-header"), Header("another-header-name", "another-secret-header")))
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))
    // Then
    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.isError shouldBe false
        resultObj.content.head shouldBe ToolContent.Text(
          "text",
          "header name: header-name, header value: my-secret-header, header name: another-header-name, header value: another-secret-header"
        )
      case _ => fail("Expected Response")

  it should "call a tool without a header value and receive 'no header' in the response" in:
    val params = Json.obj(
      "name" -> Json.fromString("headerEcho"),
      "arguments" -> Json.obj("message" -> Json.fromString("irrelevant"))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("header2"))
    val json = req.asJson

    val response = handler.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.isError shouldBe false
        resultObj.content.head shouldBe ToolContent.Text("text", "no header")
      case _ => fail("Expected Response")

  it should "not advertise an outputSchema for a tool that does not declare one" in:
    listedTools(handler).find(_.name == "echo").get.outputSchema shouldBe None

  it should "advertise the derived outputSchema of a tool that declares its output type" in:
    case class OutputItem(label: String, value: Long) derives Schema, Codec
    case class DerivedOutput(total: Long, items: List[OutputItem]) derives Schema, Codec

    val outputTool = tool("derivedOutput")
      .description("Test tool declaring its output type.")
      .input[EchoInput]
      .output[DerivedOutput]
      .handle(_ => ToolResult.structured(DerivedOutput(1, List(OutputItem("a", 1)))))

    val outputSchema = listedTools(McpHandler(McpServer(tools = List(outputTool))))
      .find(_.name == "derivedOutput")
      .get
      .outputSchema
      .getOrElse(fail("outputSchema not advertised"))

    val cursor = outputSchema.hcursor
    cursor.downField("type").as[String] shouldBe Right("object")
    cursor.downField("required").as[List[String]] shouldBe Right(List("total"))
    cursor.downField("properties").downField("items").downField("type").as[String] shouldBe Right("array")
    // nested types are referenced, with their definitions carried along in the same schema
    cursor.downField("$defs").downField("OutputItem").downField("required").as[List[String]] shouldBe Right(List("label", "value"))

  it should "advertise a raw outputSchema as given" in:
    val rawSchema = Json.obj(
      "type" -> Json.fromString("object"),
      "properties" -> Json.obj("total" -> Json.obj("type" -> Json.fromString("integer")))
    )
    val rawOutputTool = tool("rawOutput")
      .description("Test tool with a raw output schema.")
      .input[EchoInput]
      .outputJson(rawSchema)
      .handle(_ => ToolResult.structured(Json.obj("total" -> Json.fromInt(1))))

    listedTools(McpHandler(McpServer(tools = List(rawOutputTool)))).find(_.name == "rawOutput").get.outputSchema shouldBe Some(rawSchema)

  it should "return structured output next to the content, when the output type is declared" in:
    val bothTool = tool("both")
      .description("Test tool returning content and structured output.")
      .input[AddInput]
      .output[SumOutput]
      .handle(in => ToolResult.text((in.a + in.b).toString).withStructured(SumOutput(in.a + in.b)))

    val params = Json.obj(
      "name" -> Json.fromString("both"),
      "arguments" -> Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(3))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("both1"))

    val response = McpHandler(McpServer(tools = List(bothTool))).handleJsonRpc(req.asJson, Seq.empty)
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("Failed to decode response")) match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.content.head shouldBe ToolContent.Text("text", "5")
        resultObj.structuredContent shouldBe Some(SumOutput(5).asJson)
      case _ => fail("Expected Response")

  it should "serialize structured output into a text block, when the tool returns no content" in:
    val structuredOnlyTool = tool("structuredOnly")
      .description("Test tool returning structured output only.")
      .input[AddInput]
      .output[SumOutput]
      .handle(in => ToolResult.structured(SumOutput(in.a + in.b)))

    val params = Json.obj(
      "name" -> Json.fromString("structuredOnly"),
      "arguments" -> Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(3))
    )
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("structured1"))

    val response = McpHandler(McpServer(tools = List(structuredOnlyTool))).handleJsonRpc(req.asJson, Seq.empty)
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("Failed to decode response")) match
      case Response(_, _, result) =>
        val resultObj = result.as[CallToolResult].getOrElse(fail("Failed to decode result"))
        resultObj.content shouldBe List(ToolContent.Text("text", """{"sum":5}"""))
        resultObj.structuredContent shouldBe Some(SumOutput(5).asJson)
      case _ => fail("Expected Response")

  it should "accept only results matching the declared output type" in:
    // a tool that declares no output type returns content only
    assertCompiles("""tool("t").input[AddInput].handle(in => ToolResult.text(in.a.toString))""")
    assertDoesNotCompile("""tool("t").input[AddInput].handle(in => ToolResult.structured(SumOutput(in.a + in.b)))""")

    // a tool that declares one must return it, and can always fail instead
    assertCompiles("""tool("t").input[AddInput].output[SumOutput].handle(in => ToolResult.structured(SumOutput(in.a + in.b)))""")
    assertCompiles("""tool("t").input[AddInput].output[SumOutput].handle(_ => ToolResult.error("boom"))""")
    assertDoesNotCompile("""tool("t").input[AddInput].output[SumOutput].handle(in => ToolResult.text(in.a.toString))""")
    assertDoesNotCompile("""tool("t").input[AddInput].output[SumOutput].handle(_ => ToolResult.structured(EchoInput("nope")))""")

  private def listedTools(h: McpHandler[Identity, ServerContext[Identity]]): List[ToolDefinition] =
    val req: JSONRPCMessage = Request(method = "tools/list", id = RequestId("list"))
    extractJsonFromResponse(h.handleJsonRpc(req.asJson, Seq.empty)).as[JSONRPCMessage] match
      case Right(Response(_, _, result)) => result.as[ListToolsResponse].getOrElse(fail("Failed to decode result")).tools
      case _                             => fail("Expected Response")

  it should "not use type arrays for optional fields in JSON schema" in:
    case class OptionalFieldInput(requiredField: String, optionalField: Option[Long]) derives Schema, Codec
    val optionalTool = tool("optionalTest")
      .description("Test tool with optional fields.")
      .input[OptionalFieldInput]
      .handle(_ => ToolResult.text("ok"))

    val handlerWithOptional = McpHandler(McpServer(tools = List(optionalTool)))

    val req: JSONRPCMessage = Request(method = "tools/list", id = RequestId("opt1"))
    val json = req.asJson

    val response = handlerWithOptional.handleJsonRpc(json, Seq.empty)
    val respJson = extractJsonFromResponse(response)
    val resp = respJson.as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

    resp match
      case Response(_, _, result) =>
        val resultObj = result.as[ListToolsResponse].getOrElse(fail("Failed to decode result"))
        val toolDef = resultObj.tools.find(_.name == "optionalTest").get
        val inputSchema = toolDef.inputSchema

        // Check that optionalField does NOT use ["integer", "null"] type array
        // Claude API rejects this format - it should just be "integer" with the field not in required
        val optionalFieldType = inputSchema.hcursor
          .downField("properties")
          .downField("optionalField")
          .downField("type")
          .focus

        optionalFieldType match
          case Some(typeValue) =>
            // Should be a simple string "integer", not an array ["integer", "null"]
            typeValue.isString shouldBe true
            typeValue.asString.get shouldBe "integer"
          case None =>
            fail("optionalField type not found in schema")

        // Verify requiredField is in required array but optionalField is not
        val requiredFields = inputSchema.hcursor.downField("required").as[List[String]].getOrElse(Nil)
        requiredFields should contain("requiredField")
        requiredFields should not contain "optionalField"
      case _ => fail("Expected Response")

  private def featureResult(method: String, params: Option[Json], id: String): JSONRPCMessage =
    val req: JSONRPCMessage = Request(method = method, params = params, id = RequestId(id))
    val response = featuresHandler.handleJsonRpc(req.asJson, Seq.empty)
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("Failed to decode response"))

  it should "list resources" in:
    featureResult("resources/list", None, "r1") match
      case Response(_, _, result) =>
        result.as[ListResourcesResult].getOrElse(fail("result")).resources.map(_.uri) shouldBe List("test://text")
      case _ => fail("Expected Response")

  it should "read a static text resource" in:
    val params = Json.obj("uri" -> Json.fromString("test://text"))
    featureResult("resources/read", Some(params), "r2") match
      case Response(_, _, result) =>
        result.as[ReadResourceResult].getOrElse(fail("result")).contents shouldBe
          List(ResourceContents.Text(uri = "test://text", text = "hello text", mimeType = Some("text/plain")))
      case _ => fail("Expected Response")

  it should "read a templated resource, substituting variables" in:
    val params = Json.obj("uri" -> Json.fromString("test://item/42"))
    featureResult("resources/read", Some(params), "r3") match
      case Response(_, _, result) =>
        val contents = result.as[ReadResourceResult].getOrElse(fail("result")).contents
        contents.head match
          case ResourceContents.Text(uri, text, _, _) =>
            uri shouldBe "test://item/42"
            text should include("42")
          case _ => fail("Expected text contents")
      case _ => fail("Expected Response")

  it should "return a -32002 Resource not found error with data.uri for an unknown resource" in:
    val params = Json.obj("uri" -> Json.fromString("test://missing"))
    featureResult("resources/read", Some(params), "r4") match
      case Error(_, _, error) =>
        error.code shouldBe ResourceNotFound.code
        error.data.flatMap(_.hcursor.downField("uri").as[String].toOption) shouldBe Some("test://missing")
      case _ => fail("Expected Error")

  it should "list prompts" in:
    featureResult("prompts/list", None, "p1") match
      case Response(_, _, result) =>
        result.as[ListPromptsResult].getOrElse(fail("result")).prompts.map(_.name) shouldBe List("greet")
      case _ => fail("Expected Response")

  it should "get a prompt, substituting arguments" in:
    val params = Json.obj("name" -> Json.fromString("greet"), "arguments" -> Json.obj("name" -> Json.fromString("World")))
    featureResult("prompts/get", Some(params), "p2") match
      case Response(_, _, result) =>
        result.as[GetPromptResult].getOrElse(fail("result")).messages.head.content match
          case ToolContent.Text(_, text, _, _) => text should include("World")
          case _                               => fail("Expected text content")
      case _ => fail("Expected Response")

  it should "return completion values" in:
    val params = Json.obj(
      "ref" -> Json.obj("type" -> Json.fromString("ref/prompt"), "name" -> Json.fromString("greet")),
      "argument" -> Json.obj("name" -> Json.fromString("name"), "value" -> Json.fromString("A"))
    )
    featureResult("completion/complete", Some(params), "c1") match
      case Response(_, _, result) =>
        result.as[CompleteResult].getOrElse(fail("result")).completion.values shouldBe List("Alice", "Bob")
      case _ => fail("Expected Response")

  it should "set the logging level and return an empty result" in:
    val params = Json.obj("level" -> Json.fromString("info"))
    featureResult("logging/setLevel", Some(params), "l1") match
      case Response(_, _, result) => result shouldBe Json.obj()
      case _                      => fail("Expected Response")
    levelRef.get() shouldBe Some(LoggingLevel.Info)

  it should "advertise capabilities derived from registered features" in:
    featureResult("initialize", None, "i1") match
      case Response(_, _, result) =>
        val caps = result.as[InitializeResult].getOrElse(fail("result")).capabilities
        caps.resources.flatMap(_.subscribe) shouldBe Some(false)
        caps.prompts.isDefined shouldBe true
        caps.completions.isDefined shouldBe true
        caps.logging.isDefined shouldBe true
        caps.tools shouldBe None
      case _ => fail("Expected Response")

  it should "return MethodNotFound for a feature method that is not configured" in:
    // featuresServer has no subscriptions handler, so resources/subscribe is not available
    val params = Json.obj("uri" -> Json.fromString("test://text"))
    featureResult("resources/subscribe", Some(params), "n1") match
      case Error(_, _, error) => error.code shouldBe MethodNotFound.code
      case _                  => fail("Expected Error")

  private val seenRequest = new java.util.concurrent.atomic.AtomicReference(Option.empty[RequestInfo])

  private val loggingTool = tool("logs")
    .input[EchoInput]
    .streamingServerLogic[Identity]: (_, ctx, _) =>
      seenRequest.set(Some(ctx.request))
      LoggingLevel.values.foreach(level => ctx.log(level, Json.fromString(level.toString)))
      ToolResult.text("logged")

  private val streamingHandler =
    McpHandler[Identity, StreamingServerContext[Identity]](McpServer[Identity]().streaming.addStreamingTool(loggingTool))

  private def callLoggingTool(meta: Json, headers: Seq[Header] = Seq.empty): (McpResponse, List[LoggingLevel]) =
    val sent = scala.collection.mutable.ListBuffer.empty[JSONRPCMessage]
    val sink = new OutboundSink[Identity]:
      def send(message: JSONRPCMessage): Unit = sent += message
    val params = Json.obj("name" -> Json.fromString("logs"), "arguments" -> Json.obj("message" -> Json.fromString("hi")), "_meta" -> meta)
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("log"))
    val response = streamingHandler.handleJsonRpc(req.asJson, headers, info => SinkStreamingServerContext(sink, info))
    val levels = sent.toList.collect { case Notification(_, "notifications/message", Some(p)) =>
      p.as[LoggingMessageParams].toOption.get.level
    }
    (response, levels)

  private def modernToolMeta(extra: (String, Json)*): Json =
    Json.obj(
      (ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28")) +:
        (ProtocolMeta.ClientCapabilities -> Json.obj("sampling" -> Json.obj())) +:
        extra*
    )

  it should "give a handler the facts of a modern request" in:
    val clientInfo = Json.obj("name" -> Json.fromString("cli"), "version" -> Json.fromString("1.2"))
    val meta = modernToolMeta(
      ProtocolMeta.ClientInfo -> clientInfo,
      ProtocolMeta.LogLevel -> Json.fromString("warning"),
      "progressToken" -> Json.fromString("p1")
    )
    callLoggingTool(meta)._1.statusCode shouldBe sttp.model.StatusCode.Ok
    seenRequest.get() shouldBe Some(
      RequestInfo(
        protocolVersion = Some(ProtocolVersion.V2026_07_28),
        clientCapabilities = Some(ClientCapabilities(sampling = Some(Json.obj()))),
        clientInfo = Some(Implementation("cli", "1.2")),
        logLevel = Some(LoggingLevel.Warning),
        progressToken = Some(ProgressToken("p1"))
      )
    )

  it should "give a handler only the protocol version and progress token of a legacy request" in:
    val meta = Json.obj("progressToken" -> Json.fromString("p2"), ProtocolMeta.LogLevel -> Json.fromString("debug"))
    callLoggingTool(meta, Seq(Header(ProtocolMeta.ProtocolVersionHeader, "2025-11-25")))._1.statusCode shouldBe sttp.model.StatusCode.Ok
    seenRequest.get() shouldBe Some(
      RequestInfo(protocolVersion = Some(ProtocolVersion.V2025_11_25), progressToken = Some(ProgressToken("p2")))
    )

  it should "send no log messages for a modern request without a logLevel" in:
    callLoggingTool(modernToolMeta())._2 shouldBe Nil

  it should "send only log messages at or above the logLevel of a modern request" in:
    callLoggingTool(modernToolMeta(ProtocolMeta.LogLevel -> Json.fromString("error")))._2 shouldBe
      List(LoggingLevel.Error, LoggingLevel.Critical, LoggingLevel.Alert, LoggingLevel.Emergency)

  it should "send all log messages for a legacy request" in:
    callLoggingTool(Json.obj())._2 shouldBe LoggingLevel.values.toList

  private def describe(ctx: ServerContext[Identity]): String =
    s"${ctx.request.protocolVersion.map(_.name).getOrElse("-")} ${ctx.request.clientInfo.map(_.name).getOrElse("-")}"

  private val contextServer = McpServer[Identity]()
    .addTool(tool("ctx").input[EchoInput].serverLogicWithContext[Identity]((_, ctx, _) => ToolResult.text(describe(ctx))))
    .addPrompt(
      prompt("ctx").serverLogicWithContext[Identity]((_, ctx, _) =>
        GetPromptResult(messages = List(PromptMessage(Role.User, ToolContent.Text(text = describe(ctx)))))
      )
    )
    .addResource(
      resource("test://ctx").serverLogicWithContext[Identity]((ctx, _) => Right(List(ResourceContents.Text("test://ctx", describe(ctx)))))
    )
    .addResourceTemplate(
      resourceTemplate("test://ctx/{id}")
        .serverLogicWithContext[Identity]((_, uri, ctx, _) => Right(List(ResourceContents.Text(uri, describe(ctx)))))
    )

  it should "give the request facts to tool, prompt, resource and resource template logic" in:
    val meta = Json.obj(
      "_meta" -> modernToolMeta(ProtocolMeta.ClientInfo -> Json.obj("name" -> Json.fromString("cli"), "version" -> Json.fromString("1")))
    )
    val calls = List(
      "tools/call" -> Json.obj("name" -> Json.fromString("ctx"), "arguments" -> Json.obj("message" -> Json.fromString("hi"))),
      "prompts/get" -> Json.obj("name" -> Json.fromString("ctx")),
      "resources/read" -> Json.obj("uri" -> Json.fromString("test://ctx")),
      "resources/read" -> Json.obj("uri" -> Json.fromString("test://ctx/1"))
    )
    for (method, params) <- calls do
      val req: JSONRPCMessage = Request(method = method, params = Some(params.deepMerge(meta)), id = RequestId("ctx"))
      val body = extractJsonFromResponse(McpHandler(contextServer).handleJsonRpc(req.asJson, Seq.empty))
      withClue(s"$method $params"):
        body.noSpaces should include("2026-07-28 cli")

  private val samplingTool = tool("needs_sampling")
    .withRequiredClientCapabilities(ClientCapabilities(sampling = Some(Json.obj())))
    .input[EchoInput]
    .handle(in => ToolResult.text(in.message))

  private val capabilityHandler = McpHandler(McpServer[Identity]().addTool(samplingTool))

  private def samplingToolCall(meta: Json): Json =
    val params = Json.obj("name" -> Json.fromString("needs_sampling"), "arguments" -> Json.obj("message" -> Json.fromString("hi")))
    val req: JSONRPCMessage =
      Request(method = "tools/call", params = Some(params.deepMerge(Json.obj("_meta" -> meta))), id = RequestId("cap"))
    req.asJson

  private def callSamplingTool(meta: Json): McpResponse = capabilityHandler.handleJsonRpc(samplingToolCall(meta), Seq.empty)

  it should "reject a modern call of a tool that needs an undeclared client capability with -32021 and HTTP 400" in:
    val meta = Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"), ProtocolMeta.ClientCapabilities -> Json.obj())
    val response = callSamplingTool(meta)
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    capabilityHandler.validateRequest(samplingToolCall(meta), Seq.empty).map(_.statusCode) shouldBe Some(sttp.model.StatusCode.BadRequest)
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, id, err) =>
        id shouldBe RequestId("cap")
        err.code shouldBe MissingRequiredClientCapability.code
        err.data.flatMap(_.hcursor.downField("requiredCapabilities").focus) shouldBe Some(Json.obj("sampling" -> Json.obj()))
      case other => fail(s"Expected Error, got $other")

  it should "serve a modern call of a tool whose required client capabilities are declared" in:
    callSamplingTool(modernToolMeta()).statusCode shouldBe sttp.model.StatusCode.Ok

  it should "serve a legacy call of a tool that needs a client capability" in:
    callSamplingTool(Json.obj()).statusCode shouldBe sttp.model.StatusCode.Ok

  /** Calls a tool that needs `required`, from a modern client that declares `declared`. */
  private def callNeeding(required: ClientCapabilities, declared: Json): McpResponse =
    val needy = tool("needy").withRequiredClientCapabilities(required).input[EchoInput].handle(in => ToolResult.text(in.message))
    val meta = Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"), ProtocolMeta.ClientCapabilities -> declared)
    val params =
      Json.obj("name" -> Json.fromString("needy"), "arguments" -> Json.obj("message" -> Json.fromString("hi")), "_meta" -> meta)
    val req: JSONRPCMessage = Request(method = "tools/call", params = Some(params), id = RequestId("needy"))
    McpHandler(McpServer[Identity]().addTool(needy)).handleJsonRpc(req.asJson, Seq.empty)

  private def reportedMissing(response: McpResponse): Option[Json] =
    extractJsonFromResponse(response).hcursor.downField("error").downField("data").downField("requiredCapabilities").focus

  it should "check nested required client capabilities key by key" in:
    val form = ClientCapabilities(elicitation = Some(Json.obj("form" -> Json.obj())))
    def call(declared: Json) = callNeeding(form, declared).statusCode
    call(Json.obj("elicitation" -> Json.obj("url" -> Json.obj()))) shouldBe sttp.model.StatusCode.BadRequest
    call(Json.obj("elicitation" -> Json.obj("form" -> Json.obj(), "url" -> Json.obj()))) shouldBe sttp.model.StatusCode.Ok

  it should "treat an empty elicitation capability as form mode only" in:
    val form = ClientCapabilities(elicitation = Some(Json.obj("form" -> Json.obj())))
    val url = ClientCapabilities(elicitation = Some(Json.obj("url" -> Json.obj())))
    val emptyElicitation = Json.obj("elicitation" -> Json.obj())
    callNeeding(form, emptyElicitation).statusCode shouldBe sttp.model.StatusCode.Ok
    callNeeding(url, emptyElicitation).statusCode shouldBe sttp.model.StatusCode.BadRequest

  it should "list only the missing client capabilities in the -32021 error" in:
    val required = ClientCapabilities(
      sampling = Some(Json.obj()),
      elicitation = Some(Json.obj("form" -> Json.obj(), "url" -> Json.obj()))
    )
    val response = callNeeding(required, Json.obj("sampling" -> Json.obj(), "elicitation" -> Json.obj("form" -> Json.obj())))
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    reportedMissing(response) shouldBe Some(Json.obj("elicitation" -> Json.obj("url" -> Json.obj())))

  it should "serve a request whose numeric id is beyond the Int range and echo the id" in:
    val json = parseJson("""{"jsonrpc":"2.0","id":1763561090000,"method":"tools/list"}""")
    extractJsonFromResponse(handler.handleJsonRpc(json, Seq.empty)).hcursor.downField("id").focus shouldBe Some(
      Json.fromLong(1763561090000L)
    )

  private def discoverOverHttp(meta: Option[Json], versionHeader: Option[String], extraHeaders: (String, String)*): McpResponse =
    val req: JSONRPCMessage = Request(method = "server/discover", params = meta.map(m => Json.obj("_meta" -> m)), id = RequestId("dv"))
    val headers = (("Host" -> "localhost") +: ("Mcp-Method" -> "server/discover") +: extraHeaders) ++
      versionHeader.map(ProtocolMeta.ProtocolVersionHeader -> _)
    handler.handleJsonRpc(req.asJson, headers.map(Header(_, _)))

  private def errorOf(response: McpResponse): JSONRPCErrorObject =
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Error(_, _, err) => err
      case other            => fail(s"Expected Error, got $other")

  private def discoverMeta(version: String = "2026-07-28"): Json =
    Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString(version), ProtocolMeta.ClientCapabilities -> Json.obj())

  it should "answer a modern server/discover whose _meta and header are valid" in:
    val response = discoverOverHttp(Some(discoverMeta()), Some("2026-07-28"))
    response.statusCode shouldBe sttp.model.StatusCode.Ok
    extractJsonFromResponse(response).as[JSONRPCMessage].getOrElse(fail("decode")) match
      case Response(_, _, result) => result.as[DiscoverResult].isRight shouldBe true
      case other                  => fail(s"Expected Response, got $other")

  it should "answer a server/discover that declares no protocol version, or a legacy one" in:
    discoverOverHttp(None, None).statusCode shouldBe sttp.model.StatusCode.Ok
    discoverOverHttp(None, Some("2025-11-25")).statusCode shouldBe sttp.model.StatusCode.Ok

  it should "reject a modern server/discover with missing _meta keys with -32602 and HTTP 400" in:
    val missingCapabilities = Json.obj(ProtocolMeta.ProtocolVersionKey -> Json.fromString("2026-07-28"))
    val missingVersion = Json.obj(ProtocolMeta.ClientCapabilities -> Json.obj())
    for meta <- List(None, Some(missingCapabilities), Some(missingVersion)) do
      val response = discoverOverHttp(meta, Some("2026-07-28"))
      withClue(meta):
        response.statusCode shouldBe sttp.model.StatusCode.BadRequest
        errorOf(response).code shouldBe InvalidParams.code

  it should "reject a server/discover with an unsupported protocol version with -32022, the supported and the requested versions" in:
    val response = discoverOverHttp(Some(discoverMeta("v999.0.0")), Some("v999.0.0"))
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    val err = errorOf(response)
    err.code shouldBe UnsupportedProtocolVersion.code
    err.data.flatMap(_.hcursor.get[List[String]]("supported").toOption) shouldBe Some(ProtocolVersion.supported.map(_.name))
    err.data.flatMap(_.hcursor.get[String]("requested").toOption) shouldBe Some("v999.0.0")

  it should "reject a modern request whose MCP-Protocol-Version header differs from _meta with -32020, even for an unsupported _meta version" in:
    val response = discoverOverHttp(Some(discoverMeta("v999.0.0")), Some("2026-07-28"))
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    errorOf(response).code shouldBe HeaderMismatch.code

  it should "reject a modern HTTP request without the MCP-Protocol-Version header with -32020 and HTTP 400" in:
    val response = discoverOverHttp(Some(discoverMeta()), None)
    response.statusCode shouldBe sttp.model.StatusCode.BadRequest
    errorOf(response).code shouldBe HeaderMismatch.code

  it should "reject a modern server/discover over HTTP with a mismatched Mcp-Method header with -32020" in:
    val req: JSONRPCMessage = Request(method = "server/discover", params = Some(Json.obj("_meta" -> discoverMeta())), id = RequestId("dm"))
    val headers =
      Seq(Header("Host", "localhost"), Header(ProtocolMeta.ProtocolVersionHeader, "2026-07-28"), Header("Mcp-Method", "tools/list"))
    errorOf(handler.handleJsonRpc(req.asJson, headers)).code shouldBe HeaderMismatch.code
