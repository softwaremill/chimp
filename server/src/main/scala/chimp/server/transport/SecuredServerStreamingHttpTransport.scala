package chimp.server.transport

import chimp.server.*
import io.circe.Json
import sttp.model.Header
import sttp.monad.MonadError
import sttp.monad.syntax.*
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** Implementation of bidirectional MCP server using Streamable HTTP, protected by the security logic of a [[SecuredMcpServer]]. The
  * security logic runs before any MCP message is handled. If it gives a rejection, the server sends the error output and no tool logic
  * runs. If it gives a principal, the principal goes to the tool logic, together with the [[StreamingServerContext]].
  *
  * Takes an existing [[ServerStreamingHttpTransport]] as the source of the streaming machinery for the effect backend, rather than
  * extending it, so that the same backend instance - for example an `chimp.server.ox.OxServerHttpTransport` - serves both a plain
  * [[StreamingMcpServer]] and a [[SecuredStreamingMcpServer]]. Its own `path` plays no part here; only its streaming machinery is used.
  *
  * @param path
  *   The MCP endpoint path.
  * @param backend
  *   Supplies the streaming machinery for the effect type `F` and the streaming capability `Caps`.
  */
final case class SecuredServerStreamingHttpTransport[F[_], Caps, S, E, P](
    path: List[String],
    backend: ServerStreamingHttpTransport[F, Caps]
):
  def serve(server: SecuredStreamingMcpServer[F, S, E, P]): ServerEndpoint[Caps, F] =
    val handler = new McpHandler[F, SecuredStreamingServerContext[F, P]](server, canListen = true)
    val mcpEndpoint = endpoint.post
      .securityIn(server.securityInput)
      .in(path.foldLeft(emptyInput)((inputSoFar, pathComponent) => inputSoFar / pathComponent))
      .in(extractFromRequest(_.headers))
      .in(jsonBody[Json])
      .errorOut(server.errorOutput)
      .errorOutEither(jsonRejectionOutput)
      .out(statusCode)
      .out(backend.sseBody)

    ServerEndpoint(
      mcpEndpoint,
      me => (s: S) => me.map(server.securityLogic(me)(s))(_.left.map(Left(_))),
      me => { (principal: P) => (input: (Seq[Header], Json)) =>
        val (headers, json) = input
        given MonadError[F] = me
        respondWithEventStream(
          server.originCheck,
          headers,
          backend,
          handler.validateRequest(json, headers),
          handler.listenRequest(json, headers),
          handler.mayEndWithHttpError(json, headers)
        ) { sink =>
          val makeContext: RequestInfo => SecuredStreamingServerContext[F, P] =
            info => SinkSecuredStreamingServerContext(sink, info, principal)
          handler.handleJsonRpc(json, headers, makeContext)
        }.map(_.left.map(Right(_)))
      }
    )
