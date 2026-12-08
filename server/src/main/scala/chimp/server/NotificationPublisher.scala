package chimp.server

import chimp.protocol.*
import io.circe.Json
import io.circe.syntax.*
import org.slf4j.LoggerFactory
import sttp.monad.MonadError
import sttp.monad.syntax.*

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Publishes list changes and resource updates to the clients which hold a `subscriptions/listen` stream (2026-07-28) open. Give it to a
  * server with `withPublisher`. A streaming server then advertises `listChanged` for its tools, prompts and resources, and `subscribe` for
  * its resources.
  *
  * Each method returns an effect, which puts the notification on every open subscription that asked for it. The effects can be run from any
  * part of the application, concurrently. Each transport turns a subscription into its own event stream.
  */
final class NotificationPublisher[F[_]]()(using m: MonadError[F]):
  private val subscriptions = ConcurrentHashMap[Long, Subscription[F]]()
  private val nextKey = AtomicLong()
  private val closed = AtomicBoolean(false)

  /** Sends `notifications/tools/list_changed`. */
  def toolsListChanged(): F[Unit] = publish(ServerEvent.ToolsListChanged)

  /** Sends `notifications/prompts/list_changed`. */
  def promptsListChanged(): F[Unit] = publish(ServerEvent.PromptsListChanged)

  /** Sends `notifications/resources/list_changed`. */
  def resourcesListChanged(): F[Unit] = publish(ServerEvent.ResourcesListChanged)

  /** Sends `notifications/resources/updated` to the subscriptions which listed `uri`. */
  def resourceUpdated(uri: String): F[Unit] = publish(ServerEvent.ResourceUpdated(uri))

  /** Ends each open subscription with a successful `subscriptions/listen` result, for example when the server shuts down. A subscription
    * opened after this ends at once.
    */
  def close(): F[Unit] = m.suspend:
    closed.set(true)
    sequentially(openNow)(_.end())

  private def publish(event: ServerEvent): F[Unit] = m.suspend(sequentially(openNow)(_.deliver(event)))

  private def openNow: List[Subscription[F]] = subscriptions.values.asScala.toList

  private[server] def openSubscriptions: Int = subscriptions.size

  private[server] def open(id: RequestId, filter: SubscriptionFilter, output: SubscriptionOutput[F]): F[Subscription[F]] =
    m.suspend:
      val key = nextKey.getAndIncrement()
      val subscription = Subscription(id, filter, output, () => { val _ = subscriptions.remove(key) })
      val _ = subscriptions.put(key, subscription)
      subscription
        .acknowledge()
        .flatMap(_ => if closed.get then subscription.end() else m.unit(()))
        .map(_ => subscription)

private[server] def sequentially[F[_], A](items: List[A])(f: A => F[Unit])(using m: MonadError[F]): F[Unit] =
  items.foldLeft(m.unit(()))((done, item) => done.flatMap(_ => f(item)))

/** Where the messages of one subscription go. Each transport supplies its own. */
private[server] trait SubscriptionOutput[F[_]]:
  def send(message: Json): F[Unit]

  /** Called after the server sent the final `subscriptions/listen` result. */
  def close(): F[Unit]

private[server] enum ServerEvent:
  case ToolsListChanged, PromptsListChanged, ResourcesListChanged
  case ResourceUpdated(uri: String)

  def accepted(filter: SubscriptionFilter): Boolean = this match
    case ToolsListChanged     => filter.toolsListChanged.contains(true)
    case PromptsListChanged   => filter.promptsListChanged.contains(true)
    case ResourcesListChanged => filter.resourcesListChanged.contains(true)
    case ResourceUpdated(uri) => filter.resourceSubscriptions.exists(_.contains(uri))

  def notification(meta: Json): JSONRPCMessage.Notification = this match
    case ToolsListChanged     => JSONRPCMessage.Notification(method = "notifications/tools/list_changed", params = Some(meta))
    case PromptsListChanged   => JSONRPCMessage.Notification(method = "notifications/prompts/list_changed", params = Some(meta))
    case ResourcesListChanged => JSONRPCMessage.Notification(method = "notifications/resources/list_changed", params = Some(meta))
    case ResourceUpdated(uri) =>
      JSONRPCMessage.Notification(method = "notifications/resources/updated", params = Some(meta.deepMerge(Json.obj("uri" -> uri.asJson))))

/** One `subscriptions/listen` stream. Every message on it carries the id of the listen request in `_meta`.
  *
  * Until the acknowledgement is sent, published events wait in a buffer, so that they follow it, and an event published as soon as the
  * client sees the acknowledgement is not lost.
  */
private[server] final class Subscription[F[_]](
    val id: RequestId,
    filter: SubscriptionFilter,
    output: SubscriptionOutput[F],
    unregister: () => Unit
)(using m: MonadError[F]):
  import Subscription.State

  private val state = AtomicReference[State](State.Pending(Vector.empty, ending = false))
  private val meta: Map[String, Json] = Map(ProtocolMeta.SubscriptionId -> id.asJson)
  private val metaParams: Json = Json.obj("_meta" -> meta.asJson)

  def isActive: Boolean = state.get != State.Ended

  def acknowledge(): F[Unit] =
    send(
      JSONRPCMessage.Notification(
        method = "notifications/subscriptions/acknowledged",
        params = Some(SubscriptionsAcknowledgedParams(filter, Some(meta)).asJson)
      )
    ).flatMap(_ => flushPending())

  def deliver(event: ServerEvent): F[Unit] =
    if !event.accepted(filter) then m.unit(())
    else
      transition:
        case State.Pending(events, false) => State.Pending(events :+ event, ending = false) -> nothing
        case State.Live                   => State.Live -> (() => send(event.notification(metaParams)))
        case other                        => other -> nothing

  /** Ends the subscription because the client ended it; sends nothing. */
  def cancel(): Unit =
    if state.getAndSet(State.Ended) != State.Ended then unregister()

  /** Ends the subscription on the server's initiative, with a successful `subscriptions/listen` result. */
  def end(): F[Unit] = transition:
    case State.Pending(events, _) => State.Pending(events, ending = true) -> nothing
    case State.Live               => State.Ended -> finish
    case State.Ended              => State.Ended -> nothing

  /** Sends the events published while the acknowledgement was on its way, then goes live (or ends, if [[end]] came meanwhile). */
  private def flushPending(): F[Unit] = transition:
    case State.Pending(events, ending) if events.nonEmpty =>
      State.Pending(Vector.empty, ending) -> (() =>
        sequentially(events.toList)(event => send(event.notification(metaParams))).flatMap(_ => flushPending())
      )
    case State.Pending(_, false) => State.Live -> nothing
    case State.Pending(_, true)  => State.Ended -> finish
    case other                   => other -> nothing

  private def finish(): F[Unit] = m.suspend:
    unregister()
    send(JSONRPCMessage.Response(id = id, result = SubscriptionsListenResult(_meta = Some(meta)).asJson)).flatMap(_ => output.close())

  private val nothing: () => F[Unit] = () => m.unit(())

  /** Moves to the state which `step` gives, then runs its action. The action is a thunk, because an effect such as `Identity` runs at once,
    * and must not run for a state change which loses the race.
    */
  private def transition(step: State => (State, () => F[Unit])): F[Unit] = m.suspend:
    @tailrec def loop(): () => F[Unit] =
      val current = state.get
      val (next, action) = step(current)
      if state.compareAndSet(current, next) then action else loop()
    loop()()

  /** A failed send ends the subscription, so that it neither stops the delivery to other subscriptions nor fails the publisher's caller. */
  private def send(message: JSONRPCMessage): F[Unit] =
    m.suspend(output.send(message.asJson.deepDropNullValues)).handleError { case NonFatal(e) =>
      Subscription.logger.debug(s"Ending subscription $id, a message could not be sent", e)
      m.eval(cancel())
    }

private[server] object Subscription:
  private val logger = LoggerFactory.getLogger(classOf[Subscription[?]])

  private enum State:
    /** The acknowledgement is not sent yet. `ending`: the server ended the subscription meanwhile. */
    case Pending(events: Vector[ServerEvent], ending: Boolean)
    case Live
    case Ended

/** A `subscriptions/listen` request which the server accepted, with the subset of the filter it honours. */
private[server] final case class ListenRequest[F[_]](id: RequestId, filter: SubscriptionFilter, publisher: NotificationPublisher[F]):
  def open(output: SubscriptionOutput[F]): F[Subscription[F]] = publisher.open(id, filter, output)

/** The subscriptions of one stdio connection. They share its single output and are told apart by the subscription id. */
private[server] final class StdioSubscriptions[F[_]](handler: McpHandler[F, ?], write: Json => F[Unit])(using m: MonadError[F]):
  private val open = ConcurrentHashMap[RequestId, Subscription[F]]()

  /** Opens a subscription if `message` is a `subscriptions/listen` request which the server accepts, and then gives `true`. Otherwise ends
    * the subscription which a `notifications/cancelled` names, and gives `false`: the server handles the message as usual.
    */
  def accept(message: Json): F[Boolean] =
    handler.listenRequest(message, Nil) match
      case Some(request) => listen(request).map(_ => true)
      case None          => m.eval(cancel(message)).map(_ => false)

  def listen(request: ListenRequest[F]): F[Unit] =
    val output = new SubscriptionOutput[F]:
      def send(message: Json): F[Unit] = write(message)
      def close(): F[Unit] = m.suspend:
        val _ = open.values.removeIf(!_.isActive)
        write(
          (JSONRPCMessage.Notification(
            method = "notifications/cancelled",
            params = Some(CancelledParams(request.id).asJson)
          ): JSONRPCMessage).asJson.deepDropNullValues
        )
    request
      .open(output)
      .map: subscription =>
        if subscription.isActive then
          val _ = open.put(request.id, subscription)

  /** Ends the subscription which a `notifications/cancelled` from the client names; ignores any other message. */
  def cancel(message: Json): Unit =
    message.as[JSONRPCMessage] match
      case Right(JSONRPCMessage.Notification(_, "notifications/cancelled", Some(params))) =>
        params.as[CancelledParams].toOption.flatMap(cancelled => Option(open.remove(cancelled.requestId))).foreach(_.cancel())
      case _ => ()

  /** Ends each open subscription of the connection, for example when its input ends. */
  def endAll(): F[Unit] = m.suspend:
    val subscriptions = open.values.asScala.toList
    open.clear()
    sequentially(subscriptions)(_.end())
