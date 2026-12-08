package chimp.server.ox

import chimp.protocol.JSONRPCMessage
import chimp.server.{ListenRequest, OutboundSink, SubscriptionOutput}
import chimp.server.transport.ServerStreamingHttpTransport
import io.circe.Json
import io.circe.syntax.*
import ox.*
import ox.channels.Channel
import ox.flow.Flow
import sttp.model.sse.ServerSentEvent
import sttp.shared.Identity
import sttp.tapir.StreamBodyIO
import sttp.tapir.server.netty.sync.{serverSentEventsBody, OxStreams}

final class OxServerHttpTransport(path: List[String]) extends ServerStreamingHttpTransport[Identity, OxStreams](path):
  val streams: OxStreams = OxStreams

  type EventStream = Flow[ServerSentEvent]

  val sseBody: StreamBodyIO[streams.BinaryStream, EventStream, OxStreams] = serverSentEventsBody

  val emptyStream: EventStream = Flow.empty

  def eventStream(handle: OutboundSink[Identity] => Option[Json]): Flow[ServerSentEvent] =
    Flow.usingEmit: emit =>
      supervised:
        val outbound = Channel.buffered[Json](64)
        val sink = new OutboundSink[Identity]:
          def send(message: JSONRPCMessage): Unit = outbound.send(message.asJson.deepDropNullValues)
        forkDiscard:
          try handle(sink).foreach(outbound.send)
          finally outbound.done()
        outbound.foreach(json => emit(ServerSentEvent(data = Some(json.noSpaces))))

  private[server] def subscriptionStream(listen: ListenRequest[Identity]): Flow[ServerSentEvent] =
    Flow.usingEmit: emit =>
      val outbound = Channel.unlimited[Json]
      val subscription = listen.open(new SubscriptionOutput[Identity]:
        def send(message: Json): Unit =
          val _ = outbound.sendOrClosed(message)
        def close(): Unit =
          val _ = outbound.doneOrClosed())
      try outbound.foreach(json => emit(ServerSentEvent(data = Some(json.noSpaces))))
      finally subscription.cancel()
