package chimp.server.zio

import chimp.protocol.JSONRPCMessage
import chimp.server.{ListenRequest, McpResponse, OutboundSink, SubscriptionOutput}
import chimp.server.transport.{plainJsonError, ServerStreamingHttpTransport}
import io.circe.Json
import io.circe.syntax.*
import sttp.capabilities.zio.ZioStreams
import sttp.model.StatusCode
import sttp.model.sse.ServerSentEvent
import sttp.tapir.*
import sttp.tapir.ztapir.ZioServerSentEvents
import zio.stream.{Stream, ZStream}
import zio.{Duration, Queue, Task, ZIO}

import java.nio.charset.StandardCharsets

final class ZioServerHttpTransport(path: List[String]) extends ServerStreamingHttpTransport[Task, ZioStreams](path):
  val streams: ZioStreams = ZioStreams

  type EventStream = Stream[Throwable, ServerSentEvent]

  val sseBody: StreamBodyIO[streams.BinaryStream, EventStream, ZioStreams] =
    streamTextBody(ZioStreams)(CodecFormat.TextEventStream(), Some(StandardCharsets.UTF_8))
      .map(ZioServerSentEvents.parseBytesToSSE)(ZioServerSentEvents.serialiseSSEToBytes)

  val emptyStream: EventStream = ZStream.empty

  def eventStream(handle: OutboundSink[Task] => Task[McpResponse], awaitFirst: Boolean): Task[Either[(StatusCode, Json), EventStream]] =
    if awaitFirst then awaitingStream(handle)
    else
      // the handler runs in the stream's scope, so it stops when the stream ends
      ZIO.succeed(Right(ZStream.unwrapScoped {
        for
          queue <- Queue.unbounded[Outbound]
          _ <- runHandler(handle, queue).forkScoped
        yield events(ZStream.fromQueue(queue))
      }))

  /** Starts the handler before the stream, to get its first message. Until the stream runs, only this request's fiber stops the handler. */
  private def awaitingStream(handle: OutboundSink[Task] => Task[McpResponse]): Task[Either[(StatusCode, Json), EventStream]] =
    for
      queue <- Queue.unbounded[Outbound]
      // no interruption between the fork and the wait, or the worker would leak
      (worker, first) <- ZIO.uninterruptibleMask: restore =>
        restore(runHandler(handle, queue)).forkDaemon.flatMap: worker =>
          restore(queue.take.timeout(Duration.fromScala(ServerStreamingHttpTransport.FirstMessageWait)))
            .onInterrupt(worker.interrupt)
            .map(worker -> _)
    yield
      val stream = events(ZStream.fromIterable(first) ++ ZStream.fromQueue(queue)).ensuring(worker.interrupt)
      first match
        case Some(Outbound.Final(response)) => plainJsonError(response).toLeft(stream)
        case _                              => Right(stream)

  private def runHandler(handle: OutboundSink[Task] => Task[McpResponse], queue: Queue[Outbound]): Task[Unit] =
    val sink = new OutboundSink[Task]:
      def send(message: JSONRPCMessage): Task[Unit] = queue.offer(Outbound.Message(message.asJson)).unit
    handle(sink)
      .flatMap(response => queue.offer(Outbound.Final(response)))
      .catchAllCause(cause => ZIO.logWarningCause("Failed to handle the JSON-RPC message", cause))
      .ensuring(queue.offer(Outbound.Close))
      .unit

  private def events(outbound: ZStream[Any, Nothing, Outbound]): EventStream =
    outbound
      .collectWhile:
        case Outbound.Message(json)   => Some(json)
        case Outbound.Final(response) => response.body
      .collectSome
      .map(json => ServerSentEvent(data = Some(json.noSpaces)))

  /** The queue is not shut down when the stream ends: a publisher may still be offering to it, and would be interrupted. */
  private[server] def subscriptionStream(listen: ListenRequest[Task]): EventStream =
    ZStream.unwrapScoped {
      for
        queue <- Queue.unbounded[Outbound]
        output = new SubscriptionOutput[Task]:
          def send(message: Json): Task[Unit] = queue.offer(Outbound.Message(message)).unit
          def close(): Task[Unit] = queue.offer(Outbound.Close).unit
        _ <- ZIO.acquireRelease(listen.open(output))(subscription => ZIO.succeed(subscription.cancel()))
      yield ZStream.fromQueue(queue).collectWhile { case Outbound.Message(json) => ServerSentEvent(data = Some(json.noSpaces)) }
    }

  private enum Outbound:
    case Message(json: Json)
    case Final(response: McpResponse)
    case Close
