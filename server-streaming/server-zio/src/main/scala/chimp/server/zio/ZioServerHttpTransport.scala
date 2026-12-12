package chimp.server.zio

import chimp.protocol.JSONRPCMessage
import chimp.server.{ListenRequest, OutboundSink, SubscriptionOutput}
import chimp.server.transport.ServerStreamingHttpTransport
import io.circe.Json
import io.circe.syntax.*
import sttp.capabilities.zio.ZioStreams
import sttp.model.sse.ServerSentEvent
import sttp.tapir.*
import sttp.tapir.ztapir.ZioServerSentEvents
import zio.stream.{Stream, ZStream}
import zio.{Queue, Task, ZIO}

import java.nio.charset.StandardCharsets

final class ZioServerHttpTransport(path: List[String]) extends ServerStreamingHttpTransport[Task, ZioStreams](path):
  val streams: ZioStreams = ZioStreams

  type EventStream = Stream[Throwable, ServerSentEvent]

  val sseBody: StreamBodyIO[streams.BinaryStream, EventStream, ZioStreams] =
    streamTextBody(ZioStreams)(CodecFormat.TextEventStream(), Some(StandardCharsets.UTF_8))
      .map(ZioServerSentEvents.parseBytesToSSE)(ZioServerSentEvents.serialiseSSEToBytes)

  val emptyStream: EventStream = ZStream.empty

  def eventStream(handle: OutboundSink[Task] => Task[Option[Json]]): Task[EventStream] =
    ZIO.succeed {
      ZStream.unwrapScoped {
        for
          queue <- Queue.unbounded[Outbound]
          sink = new OutboundSink[Task]:
            def send(message: JSONRPCMessage): Task[Unit] =
              queue.offer(Outbound.Message(message.asJson)).unit
          _ <- handle(sink)
            .flatMap(response => ZIO.foreachDiscard(response)(json => queue.offer(Outbound.Message(json))))
            .ensuring(queue.offer(Outbound.Close))
            .catchAllCause(_ => ZIO.unit)
            .forkScoped
        yield ZStream.fromQueue(queue).collectWhile { case Outbound.Message(json) => ServerSentEvent(data = Some(json.noSpaces)) }
      }
    }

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
    case Close
