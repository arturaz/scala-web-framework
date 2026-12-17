package framework.utils

import framework.api.{FrameworkEndpoints, FrameworkHeaders}
import framework.data.{AppBaseUri, EndpointRealtime, FrameworkDateTime}
import framework.data.EndpointRealtime.{ClientConnectionMode, Transport}
import framework.exts.*
import framework.exts.OnRealtimeStreamError.OnErrorAction
import framework.sourcecode.DefinedAt
import org.scalajs.dom.{Event, EventSource, EventSourceInit, MessageEvent, WebSocket}
import sttp.model.Uri

import scala.concurrent.duration.*

trait EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] {

  /** Implementation helper for [[raw]]. */
  protected def rawImpl(
    securityParams: SecurityInput,
    params: Input,
    reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]] = Some(
      OnRealtimeStreamError.default[SecurityInput, Input, MessageEvent]
    ),
    createUri: (SecurityInput, Input) => Uri,
    createEventStream: Uri => EventStream[MessageEvent],
    createEithersEventStream: Uri => EventStream[Either[Event, MessageEvent]],
  )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
    reconnectOnError match {
      case None =>
        val uri = createUri(securityParams, params)
        createEventStream(uri)

      case Some(onError) =>
        def stream(securityParams: SecurityInput, params: Input, index: Int): EventStream[MessageEvent] = {
          val uri = createUri(securityParams, params)

          createEithersEventStream(uri).flatMapSwitch {
            case Right(value) =>
              onError.onMessage(value)
              EventStream.fromValue(value)

            case Left(error) =>
              onError.onError(uri, error, index, securityParams, params)(using definedAt) match {
                case OnRealtimeStreamError.OnErrorAction.ReconnectAfter(newSecurityParams, newParams, wait) =>
                  EventStream
                    .delay(wait.toMillis.toInt)
                    .flatMapSwitch(_ => stream(newSecurityParams, newParams, index + 1))

                case OnRealtimeStreamError.OnErrorAction.ReconnectWith(stream) =>
                  stream

                case OnRealtimeStreamError.OnErrorAction.Stop =>
                  EventStream.empty
              }

          }
        }

        stream(securityParams, params, 0)
    }
  }

  /** Turns the endpoint into a server-sent event stream without decoding.
    *
    * @param reconnectOnError
    *   If [[Some]] then when an error occurs the stream will be reconnected.
    * @param withCredentials
    *   A boolean value, defaulting to false, indicating if CORS should be set to include credentials.
    */
  def raw(
    securityParams: SecurityInput,
    params: Input,
    now: () => FrameworkDateTime = FrameworkDateTime.now,
    reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]] = Some(
      OnRealtimeStreamError.default[SecurityInput, Input, MessageEvent]
    ),
    withCredentials: Boolean = false,
  )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent]

  /** Turns the endpoint into a server-sent event stream.
    *
    * Decoding failures will throw an exception.
    *
    * @param withCredentials
    *   A boolean value, defaulting to false, indicating if CORS should be set to include credentials.
    */
  def apply(
    securityParams: SecurityInput,
    params: Input,
    decode: String => Either[String, Output],
    now: () => FrameworkDateTime = FrameworkDateTime.now,
    reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, (MessageEvent, Output)]] = Some(
      OnRealtimeStreamError.default[SecurityInput, Input, (MessageEvent, Output)]
    ),
    withCredentials: Boolean = false,
  )(using
    baseUri: AppBaseUri,
    definedAt: DefinedAt,
  ): EventStream[(MessageEvent, Output)] = {
    val modifiedReconnectOnError = reconnectOnError.map { original =>
      original.withOnMessage[MessageEvent] { _ =>
        // Do nothing here, we are going to invoke the handler on the original after decoding the message.
      }
    }

    val evtStream = raw(securityParams, params, now, modifiedReconnectOnError, withCredentials)
    evtStream.map { evt =>
      val either = for {
        dataStr <- evt.data match {
          case str: String => Right(str)
          case other       => Left(s"Event data is not a string: $other")
        }
        output <- decode(dataStr).left.map(err => s"Failed to decode event data '$dataStr': $err")
      } yield (evt, output)

      either match {
        case Left(err) => throw new Exception(err)
        case Right(value) =>
          reconnectOnError match {
            case None          =>
            case Some(handler) => handler.onMessage(value)
          }

          value
      }
    }
  }

  /** Turns the endpoint into a server-sent event stream, decoding the messages as JSON.
    *
    * Decoding failures will throw an exception.
    *
    * @param withCredentials
    *   A boolean value, defaulting to false, indicating if CORS should be set to include credentials.
    */
  def json(
    securityParams: SecurityInput,
    params: Input,
    now: () => FrameworkDateTime = FrameworkDateTime.now,
    reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, (MessageEvent, Output)]] = Some(
      OnRealtimeStreamError.default[SecurityInput, Input, (MessageEvent, Output)]
    ),
    withCredentials: Boolean = false,
  )(using
    baseUri: AppBaseUri,
    codec: CirceDecoder[Output],
    definedAt: DefinedAt,
  ): EventStream[(MessageEvent, Output)] = {
    apply(
      securityParams,
      params,
      codec.parseAndDecode(_).left.map(err => s"Failed to decode event data: $err"),
      now,
      reconnectOnError,
      withCredentials,
    )
  }
}

/** Callbacks for transport fallback lifecycle events. */
trait RealtimeFallbackCallbacks {

  /** Called when the connection falls back to a less preferred transport, or the probe selects one. */
  def onFallbackTo(transport: Transport): Unit

  /** Called when SSE connection succeeds (first message received). */
  def onSSESuccess(): Unit
}
object RealtimeFallbackCallbacks {
  val noOp: RealtimeFallbackCallbacks = new RealtimeFallbackCallbacks {
    def onFallbackTo(transport: Transport): Unit = ()
    def onSSESuccess(): Unit = ()
  }

  /** Creates callbacks that persist the fallback state to a [[PersistedVar]].
    *
    * @param persistedVar
    *   The persisted var to update when fallback occurs or SSE succeeds.
    * @param recoveryTimeout
    *   How long to stay on the fallback transport before probing again.
    * @param logger
    *   Logger for logging fallback events. Use [[JSLogger.noOp]] to disable logging.
    */
  def persisted(
    persistedVar: PersistedVar[ClientConnectionMode],
    recoveryTimeout: FiniteDuration = ClientConnectionMode.defaultRecoveryTimeout,
    logger: JSLogger = JSLogger.noOp,
  ): RealtimeFallbackCallbacks = new RealtimeFallbackCallbacks {
    def onFallbackTo(transport: Transport): Unit = {
      persistedVar.underlying.now() match {
        case ClientConnectionMode.Auto(pinned) =>
          val now = FrameworkDateTime.now()
          pinned match {
            case Some(pinned) if pinned.transport == transport && pinned.until - now > Duration.Zero =>
              // Already pinned, do not change the mode to not trigger reconnections.
              ()
            case Some(_) | None =>
              val until = now + recoveryTimeout
              logger.info(show"Falling back to $transport. Will probe the transports again at $until")
              persistedVar.setAndPersist(ClientConnectionMode.Auto(Some(ClientConnectionMode.Pinned(transport, until))))
          }
        case ClientConnectionMode.ServerSentEvents | ClientConnectionMode.WebSocket |
            ClientConnectionMode.LongPolling =>
          // Manual override, don't change
          ()
      }
    }

    def onSSESuccess(): Unit = {
      persistedVar.underlying.now() match {
        case ClientConnectionMode.Auto(Some(_)) =>
          // SSE works again, clear the pin
          logger.info("SSE connection succeeded, clearing the pinned transport")
          persistedVar.setAndPersist(ClientConnectionMode.Auto(None))
        case ClientConnectionMode.Auto(None) | ClientConnectionMode.ServerSentEvents | ClientConnectionMode.WebSocket |
            ClientConnectionMode.LongPolling =>
          // Already in normal mode or manual override, nothing to do
          ()
      }
    }
  }
}

object EndpointRealtimeStreamBuilder {

  /** Connects using the best working transport, falling back SSE → WebSocket → long polling when the connection keeps
    * failing.
    *
    * Unless `pinned` is set, the transports are first probed using [[FrameworkEndpoints.RealtimeTransportProbe]]: SSE
    * wins if it works, then WebSocket, then long polling. If nothing works, SSE is used and the normal reconnection
    * logic applies.
    *
    * A transport falls back to the next one after `maxFailuresBeforeFallback` failures without receiving a message in
    * between. A transport that has delivered messages is considered working, so a server restart does not cause a
    * fallback.
    *
    * @param pinned
    *   if set and not expired, skips probing and starts with the pinned transport.
    * @param logLevel
    *   when None no logging is performed
    */
  def withFallback[F[_], SecurityInput, Input, Output, AuthError, Requirements](
    e: EndpointRealtime[F, SecurityInput, Input, Output, AuthError, Requirements],
    callbacks: RealtimeFallbackCallbacks,
    pinned: Option[ClientConnectionMode.Pinned],
    maxFailuresBeforeFallback: Int = 3,
    waitFor: Int => FiniteDuration = OnRealtimeStreamError.defaultWaitFor,
    minTimeWSProbeTakes: FiniteDuration = 1.second,
    minTimeLongPollProbeTakes: FiniteDuration = 2.seconds,
    probeTimeout: FiniteDuration = 8.seconds,
    logLevel: Option[LogLevel] = Some(LogLevel.Debug),
  )(using
    transportProbe: FrameworkEndpoints.RealtimeTransportProbe
  ): EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] =
    new {
      // Track whether we've notified SSE success for this connection
      private var sseSuccessNotified = false

      private def probeTransport(
        now: () => FrameworkDateTime,
        withCredentials: Boolean,
      )(using baseUri: AppBaseUri): IO[Transport] = {
        val probe = transportProbe.realtimeTransportProbe
        val timestamp = now()
        val (tracingName, tracingValue) = FrameworkHeaders.`X-Request-Started-At`(timestamp)
        def uriFor(uri: Uri) = uri.addParam(tracingName, tracingValue)

        val sseUri = uriFor(probe.sse.toReq((), timestamp).uri).toString
        val wsUri = uriFor(probe.webSocketAsSSE.toReq((), timestamp).uri).toString
        val longPollUri = probe.longPoll.toReq((), timestamp).uri

        val sseOptions = scala.scalajs.js.Dynamic
          .literal(withCredentials = withCredentials)
          .asInstanceOf[EventSourceInit]

        def outcome(stream: EventStream[Either[Event, MessageEvent]], transport: Transport, minTime: FiniteDuration) =
          stream
            .map(_.toOption.as(transport))
            .toIO
            .flatMap {
              case some @ Some(_) => IO.pure(some).takeAtLeast(minTime)
              case None           => IO.pure(Option.empty[Transport])
            }

        val sseOutcomeIO =
          outcome(
            EventStream.fromDomEventSourceEither(EventSource(sseUri, sseOptions)),
            Transport.ServerSentEvents,
            Duration.Zero,
          )
        val wsOutcomeIO =
          outcome(EventStream.fromWebSocketEither(WebSocket(wsUri)), Transport.WebSocket, minTimeWSProbeTakes)
        val longPollOutcomeIO =
          outcome(
            EventStream.fromLongPollEither((onEvent, onEnd) =>
              LongPollConnection(
                longPollUri,
                prepareUri = LongPollConnection.withClientRequestTracing(_, now),
                withCredentials = withCredentials,
                retryDelays = Nil,
                onEvent = onEvent,
                onEnd = onEnd,
              )
            ),
            Transport.LongPolling,
            minTimeLongPollProbeTakes,
          )

        IO
          .raceSome(sseOutcomeIO, IO.raceSome(wsOutcomeIO, longPollOutcomeIO))
          .flatTap {
            case Some(transport) =>
              logLevel match {
                case None => IO.unit
                case Some(level) =>
                  IO(log.at(level, show"Transport probe succeeded for $transport for ${e.showShort}"))
              }
            case None => IO.unit
          }
          .flatMap {
            case None =>
              IO {
                log.warning(show"Transport probe failed for all transports, defaulting to SSE for ${e.showShort}")
                Transport.ServerSentEvents
              }
            case Some(transport) =>
              IO.pure(transport)
          }
          .timeoutTo(
            probeTimeout,
            IO {
              log.warning(
                show"Transport probe timed out in ${probeTimeout.prettyForDebug}, defaulting to SSE for ${e.showShort}"
              )
              Transport.ServerSentEvents
            },
          )
      }

      /** Connects with `transport`, falling back to the next transport if it keeps failing. */
      private def streamWithFallback(
        transport: Transport,
        securityParams: SecurityInput,
        params: Input,
        now: () => FrameworkDateTime,
        reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]],
        withCredentials: Boolean,
      )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
        val fallbackReconnectOnError = new OnRealtimeStreamError[SecurityInput, Input, MessageEvent] {
          // Consecutive failures without receiving a message in between.
          private var failuresWithoutMessage = 0

          override def onMessage(msg: MessageEvent): Unit = {
            failuresWithoutMessage = 0
            transport match {
              case Transport.ServerSentEvents if !sseSuccessNotified =>
                // First successful SSE message - notify callback
                sseSuccessNotified = true
                callbacks.onSSESuccess()
              case Transport.ServerSentEvents | Transport.WebSocket | Transport.LongPolling =>
                ()
            }
            reconnectOnError.foreach(_.onMessage(msg))
          }

          override def onError(
            uri: Uri,
            error: Event,
            connectionIndex: Int,
            securityParams: SecurityInput,
            params: Input,
          )(using DefinedAt): OnErrorAction[SecurityInput, Input] = {
            failuresWithoutMessage += 1

            // Let the original handler decide the parameters (e.g. to resume from the last message) and the delay.
            val action = reconnectOnError match {
              case None => OnErrorAction.ReconnectAfter(securityParams, params, waitFor(connectionIndex))
              case Some(reconnectOnError) =>
                reconnectOnError.onError(uri, error, connectionIndex, securityParams, params)
            }

            val shouldFallBack = reconnectOnError.isEmpty || failuresWithoutMessage >= maxFailuresBeforeFallback

            (transport.fallback, action) match {
              case (Some(next), OnErrorAction.ReconnectAfter(newSecurityParams, newParams, delay)) if shouldFallBack =>
                log.info(
                  show"withFallback: $failuresWithoutMessage failure(s) with $transport for ${e.showShort}, " +
                    show"falling back to $next in ${delay.prettyForDebug}"
                )
                callbacks.onFallbackTo(next)
                OnErrorAction.ReconnectWith(
                  EventStream
                    .delay(delay.toMillis.toIntClamped)
                    .flatMapSwitch(_ =>
                      streamWithFallback(next, newSecurityParams, newParams, now, reconnectOnError, withCredentials)
                    )
                )
              case (_, _) if reconnectOnError.isEmpty =>
                // The caller does not want reconnections and there is nothing to fall back to.
                OnErrorAction.Stop
              case (_, action) =>
                action
            }
          }
        }

        e.toRealtimeStream(transport)
          .raw(securityParams, params, now, Some(fallbackReconnectOnError), withCredentials = withCredentials)
      }

      override def raw(
        securityParams: SecurityInput,
        params: Input,
        now: () => FrameworkDateTime,
        reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]],
        withCredentials: Boolean,
      )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
        sseSuccessNotified = false

        val startWith = pinned.filter(_.until - FrameworkDateTime.now() > Duration.Zero) match {
          case Some(pinned) =>
            IO.pure(pinned.transport)
          case None =>
            probeTransport(now, withCredentials).flatTap {
              case Transport.ServerSentEvents                                => IO(callbacks.onSSESuccess())
              case transport @ (Transport.WebSocket | Transport.LongPolling) => IO(callbacks.onFallbackTo(transport))
            }
        }

        EventStream
          .fromFuture(startWith.unsafeToFuture())
          .flatMapSwitch(streamWithFallback(_, securityParams, params, now, reconnectOnError, withCredentials))
      }
    }
}
