package chimp.server

import chimp.protocol.*
import io.circe.syntax.*
import io.circe.{Codec, Json}
import org.scalatest.Assertion
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers
import sttp.tapir.Schema

import java.net.{Socket, URI}
import java.nio.charset.StandardCharsets
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.Future

/** A client which disconnects over Streamable HTTP stops the handler, also before the handler sends its first message. Only for effects
  * whose handlers can be interrupted.
  */
trait McpServerDisconnectHttpTests[F[_]] extends AsyncFlatSpec with Matchers:
  this: ToFuture[F] =>

  /** Serves `server` on a streaming HTTP endpoint and runs the blocking `test` with the endpoint's URI. */
  protected def withStreamingHttpEndpoint(server: StreamingMcpServer[F])(test: URI => Assertion): Future[Assertion]

  private case class NoInput() derives Codec, Schema

  "a streaming HTTP server" should "stop the handler when the client disconnects before the first message" in:
    val started = CountDownLatch(1)
    val stopped = CountDownLatch(1)
    val server = StreamingMcpServer[F]().addTool(
      tool("hang")
        .input[NoInput]
        .serverLogic[F]((_, _) =>
          started.countDown()
          monad.ensure2(monad.map(sleep(60000))(_ => ToolResult.text("late")), monad.eval(stopped.countDown()))
        )
    )
    withStreamingHttpEndpoint(server): uri =>
      // a modern tools/call, so the transport waits for the handler's first message
      val meta = Json.obj(ProtocolMeta.ProtocolVersionKey -> "2026-07-28".asJson, ProtocolMeta.ClientCapabilities -> Json.obj())
      val body = Json
        .obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "tools/call".asJson,
          "params" -> Json.obj("name" -> "hang".asJson, "arguments" -> Json.obj(), "_meta" -> meta)
        )
        .noSpaces
        .getBytes(StandardCharsets.UTF_8)
      val head =
        s"""POST ${uri.getPath} HTTP/1.1\r
           |Host: ${uri.getHost}:${uri.getPort}\r
           |Content-Type: application/json\r
           |Accept: application/json, text/event-stream\r
           |${ProtocolMeta.ProtocolVersionHeader}: 2026-07-28\r
           |Mcp-Method: tools/call\r
           |Mcp-Name: hang\r
           |Content-Length: ${body.length}\r
           |\r
           |""".stripMargin
      val socket = Socket(uri.getHost, uri.getPort)
      // close with a reset, so that the server notices the disconnect at once
      socket.setSoLinger(true, 0)
      try
        socket.getOutputStream.write(head.getBytes(StandardCharsets.UTF_8) ++ body)
        socket.getOutputStream.flush()
        started.await(5, TimeUnit.SECONDS) shouldBe true
      finally socket.close()
      stopped.await(10, TimeUnit.SECONDS) shouldBe true
