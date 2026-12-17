package chimp.server.ox

import chimp.protocol.JSONRPCMessage
import chimp.server.{ListenRequest, McpResponse, OutboundSink, SubscriptionOutput}
import chimp.server.transport.{plainJsonError, ServerStreamingHttpTransport}
import io.circe.Json
import io.circe.syntax.*
import ox.*
import org.slf4j.LoggerFactory
import ox.channels.{selectOrClosedWithin, Channel}
import ox.flow.{Flow, FlowEmit}
import sttp.model.StatusCode
import sttp.model.sse.ServerSentEvent
import sttp.shared.Identity
import sttp.tapir.StreamBodyIO
import sttp.tapir.server.netty.sync.{serverSentEventsBody, OxStreams}

import scala.util.control.NonFatal

final class OxServerHttpTransport(path: List[String]) extends ServerStreamingHttpTransport[Identity, OxStreams](path):
  private val log = LoggerFactory.getLogger(classOf[OxServerHttpTransport])

  val streams: OxStreams = OxStreams

  type EventStream = Flow[ServerSentEvent]

  val sseBody: StreamBodyIO[streams.BinaryStream, EventStream, OxStreams] = serverSentEventsBody

  val emptyStream: EventStream = Flow.empty

  def eventStream(handle: OutboundSink[Identity] => McpResponse, awaitFirst: Boolean): Either[(StatusCode, Json), Flow[ServerSentEvent]] =
    if awaitFirst then awaitingStream(handle)
    else
      // the handler runs in the stream's scope, so it stops when the stream ends
      Right(Flow.usingEmit: emit =>
        supervised:
          val outbound = Channel.buffered[Outbound](64)
          forkDiscard(runHandler(handle, outbound))
          outbound.foreach(emitBody(emit)))

  /** Starts the handler before the stream, to get its first message. Until the stream runs, only this request's thread stops the handler.
    */
  private def awaitingStream(handle: OutboundSink[Identity] => McpResponse): Either[(StatusCode, Json), Flow[ServerSentEvent]] =
    val outbound = Channel.buffered[Outbound](64)
    val worker = oxThreadFactory.newThread(() => runHandler(handle, outbound))
    worker.start()
    def stop(): Unit =
      outbound.doneOrClosed().discard
      worker.interrupt()
    def stream(first: Option[Outbound]): Flow[ServerSentEvent] =
      Flow.usingEmit: emit =>
        try
          first.foreach(emitBody(emit))
          outbound.foreach(emitBody(emit))
        finally stop()
    val first =
      try selectOrClosedWithin(ServerStreamingHttpTransport.FirstMessageWait, WaitEnded)(outbound)
      catch
        case e: InterruptedException =>
          stop()
          throw e
    first match
      case first @ Outbound.Final(response) => plainJsonError(response).toLeft(stream(Some(first)))
      case first: Outbound                  => Right(stream(Some(first)))
      case _                                => Right(stream(None))

  private def runHandler(handle: OutboundSink[Identity] => McpResponse, outbound: Channel[Outbound]): Unit =
    val sink = new OutboundSink[Identity]:
      def send(message: JSONRPCMessage): Unit = outbound.sendOrClosed(Outbound.Message(message.asJson.deepDropNullValues)).discard
    try outbound.sendOrClosed(Outbound.Final(handle(sink))).discard
    catch
      case _: InterruptedException => () // the stream ended
      case NonFatal(e)             => log.warn("Failed to handle the JSON-RPC message", e)
    finally outbound.doneOrClosed().discard

  private def emitBody(emit: FlowEmit[ServerSentEvent])(item: Outbound): Unit = item match
    case Outbound.Message(json)   => emit(ServerSentEvent(data = Some(json.noSpaces)))
    case Outbound.Final(response) => response.body.foreach(json => emit(ServerSentEvent(data = Some(json.noSpaces))))

  private enum Outbound:
    case Message(json: Json)
    case Final(response: McpResponse)

  private case object WaitEnded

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
