package chimp.server.pekko

import chimp.protocol.JSONRPCMessage
import chimp.server.{ListenRequest, McpResponse, OutboundSink, SubscriptionOutput}
import chimp.server.transport.{plainJsonError, ServerStreamingHttpTransport}
import io.circe.Json
import io.circe.syntax.*
import org.apache.pekko.NotUsed
import org.apache.pekko.stream.scaladsl.{Sink, Source}
import org.apache.pekko.stream.{Materializer, OverflowStrategy}
import org.slf4j.LoggerFactory
import sttp.capabilities.pekko.PekkoStreams
import sttp.model.StatusCode
import sttp.model.sse.ServerSentEvent
import sttp.tapir.server.pekkohttp.PekkoServerSentEvents
import sttp.tapir.{streamTextBody, CodecFormat, StreamBodyIO}

import java.nio.charset.StandardCharsets
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.{Failure, Success, Try}

final class PekkoServerHttpTransport(
    path: List[String],
    outboundBufferSize: Int = PekkoOutbound.defaultBufferSize,
    maxConcurrentSends: Int = PekkoOutbound.defaultMaxConcurrentSends
)(using mat: Materializer)
    extends ServerStreamingHttpTransport[Future, PekkoStreams](path):

  private val log = LoggerFactory.getLogger(classOf[PekkoServerHttpTransport])

  private given ExecutionContext = mat.executionContext

  val streams: PekkoStreams = PekkoStreams

  type EventStream = Source[ServerSentEvent, Any]

  val sseBody: StreamBodyIO[streams.BinaryStream, EventStream, PekkoStreams] =
    streamTextBody(PekkoStreams)(CodecFormat.TextEventStream(), Some(StandardCharsets.UTF_8))
      .map(PekkoServerSentEvents.parseBytesToSSE)(PekkoServerSentEvents.serialiseSSEToBytes)

  val emptyStream: EventStream = Source.empty[ServerSentEvent]

  def eventStream(
      handle: OutboundSink[Future] => Future[McpResponse],
      awaitFirst: Boolean
  ): Future[Either[(StatusCode, Json), EventStream]] =
    val (queue, outbound) =
      Source.queue[Outbound](outboundBufferSize, OverflowStrategy.backpressure, maxConcurrentSends).preMaterialize()
    val sink = new OutboundSink[Future]:
      def send(message: JSONRPCMessage): Future[Unit] = PekkoOutbound.offer(queue, Outbound.Message(message.asJson.deepDropNullValues))
    Try(handle(sink))
      .fold(Future.failed, identity)
      .onComplete:
        case Success(response) => PekkoOutbound.offer(queue, Outbound.Final(response)).onComplete(_ => queue.complete())
        case Failure(t)        =>
          log.warn("Failed to handle the JSON-RPC message", t)
          queue.complete()
    if !awaitFirst then Future.successful(Right(events(outbound)))
    else
      val split = outbound.prefixAndTail(1).runWith(Sink.head)
      val waitEnded = Promise[Option[(Seq[Outbound], Source[Outbound, NotUsed])]]()
      val timer = mat.scheduleOnce(ServerStreamingHttpTransport.FirstMessageWait, () => { val _ = waitEnded.trySuccess(None) })
      split.onComplete { _ =>
        val _ = timer.cancel()
      }
      val stream = events(Source.futureSource(split.map((first, rest) => Source(first) ++ rest)))
      Future
        .firstCompletedOf(List(split.map(Some(_)), waitEnded.future))
        .map:
          case Some((Seq(Outbound.Final(response)), rest)) =>
            plainJsonError(response) match
              case Some(error) =>
                val _ = rest.runWith(Sink.ignore)
                Left(error)
              case None => Right(stream)
          case _ => Right(stream)

  private def events(outbound: Source[Outbound, ?]): EventStream =
    outbound
      .mapConcat:
        case Outbound.Message(json)   => List(json)
        case Outbound.Final(response) => response.body.toList
      .map(json => ServerSentEvent(data = Some(json.noSpaces)))

  private[server] def subscriptionStream(listen: ListenRequest[Future]): EventStream =
    Source
      .queue[Json](outboundBufferSize, OverflowStrategy.backpressure, maxConcurrentSends)
      .mapMaterializedValue: queue =>
        listen.open(new SubscriptionOutput[Future]:
          def send(message: Json): Future[Unit] = PekkoOutbound.offer(queue, message)
          def close(): Future[Unit] = Future.successful(queue.complete()))
      .watchTermination(): (subscription, done) =>
        done.onComplete(_ => subscription.foreach(_.cancel()))
        NotUsed
      .map(json => ServerSentEvent(data = Some(json.noSpaces)))

  private enum Outbound:
    case Message(json: Json)
    case Final(response: McpResponse)
