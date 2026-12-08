package chimp.server.transport

import chimp.protocol.JSONRPCMessage
import chimp.server.*
import chimp.transport.{StdioFraming, StdioLineReader}
import io.circe.parser
import io.circe.syntax.*
import org.slf4j.LoggerFactory
import sttp.monad.{IdentityMonad, MonadError}
import sttp.shared.Identity

import java.io.{BufferedWriter, InputStream, OutputStream, OutputStreamWriter}
import java.nio.charset.StandardCharsets

/** A synchronous implementation of MCP server using stdio transport. Exchanges line-delimited JSON-RPC messages over its standard input and
  * output.
  *
  * @param in
  *   Server input stream.
  * @param out
  *   Server output stream.
  * @param maxLineLength
  *   The maximum length of a single incoming line, in bytes. Reading a longer line fails the transport with a
  *   [[chimp.transport.McpLineTooLongException]].
  */
final class ServerStdioTransport(
    in: InputStream = System.in,
    out: OutputStream = System.out,
    maxLineLength: Int = StdioFraming.defaultMaxLineLength
) extends ServerTransport[Identity, Unit]
    with StreamingServerTransport[Identity, Unit]:

  private val log = LoggerFactory.getLogger(classOf[ServerStdioTransport])

  def serve(server: McpServer[Identity]): Unit = serve(server.streaming)

  def serve(server: StreamingMcpServer[Identity]): Unit =
    given MonadError[Identity] = IdentityMonad
    val handler = new McpHandler[Identity, StreamingServerContext[Identity]](server, canListen = true)
    val reader = StdioLineReader(in, maxLineLength)
    val writer = BufferedWriter(OutputStreamWriter(out, StandardCharsets.UTF_8))

    def writeLine(json: io.circe.Json): Unit =
      writer.synchronized:
        writer.write(json.noSpaces)
        writer.newLine()
        writer.flush()

    val sink = new OutboundSink[Identity]:
      def send(message: JSONRPCMessage): Identity[Unit] = writeLine(message.asJson.deepDropNullValues)

    val makeContext: RequestInfo => StreamingServerContext[Identity] =
      info => SinkStreamingServerContext(sink, info)

    val subscriptions = StdioSubscriptions[Identity](handler, writeLine)

    try
      reader.lines
        .filter(_.nonEmpty)
        .foreach: line =>
          parser.parse(line) match
            case Right(json) =>
              if !subscriptions.accept(json) then handler.handleJsonRpc(json, Nil, makeContext).body.foreach(writeLine)
            case Left(error) => log.warn(s"Failed to parse JSON-RPC line: ${error.getMessage}; raw: $line")
    finally subscriptions.endAll()
