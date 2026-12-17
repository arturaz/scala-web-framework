package framework.utils

import cats.derived.*
import framework.api.{FrameworkEndpoints, FrameworkHeaders}
import framework.data.{AppBaseUri, EndpointRealtime, FrameworkDateTime}
import framework.exts.*
import framework.exts.OnRealtimeStreamError.OnErrorAction
import framework.sourcecode.DefinedAt
import org.scalajs.dom.{Event, EventSource, EventSourceInit, MessageEvent, WebSocket}
import sttp.model.Uri

import scala.concurrent.Future
import scala.concurrent.duration.*
import scala.scalajs.js.JSON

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

/** Callbacks for SSE/WebSocket fallback lifecycle events. */
trait RealtimeFallbackCallbacks {

  /** Called when SSE fails and we switch to WebSocket. */
  def onFallbackToWebSocket(): Unit

  /** Called when SSE connection succeeds (first message received). */
  def onSSESuccess(): Unit
}
object RealtimeFallbackCallbacks {
  val noOp: RealtimeFallbackCallbacks = new RealtimeFallbackCallbacks {
    def onFallbackToWebSocket(): Unit = ()
    def onSSESuccess(): Unit = ()
  }

  /** Creates callbacks that persist the fallback state to a [[PersistedVar]].
    *
    * @param persistedVar
    *   The persisted var to update when fallback occurs or SSE succeeds.
    * @param recoveryTimeout
    *   How long to stay on WebSocket before trying SSE again.
    * @param logger
    *   Logger for logging fallback events. Use [[JSLogger.noOp]] to disable logging.
    */
  def persisted(
    persistedVar: PersistedVar[EndpointRealtime.ClientConnectionMode],
    recoveryTimeout: FiniteDuration = EndpointRealtime.ClientConnectionMode.defaultRecoveryTimeout,
    logger: JSLogger = JSLogger.noOp,
  ): RealtimeFallbackCallbacks = new RealtimeFallbackCallbacks {
    def onFallbackToWebSocket(): Unit = {
      persistedVar.underlying.now() match {
        case EndpointRealtime.ClientConnectionMode.SSEWithWebSocketFallback(_) =>
          // Set forced WS mode for the recovery timeout
          val tryAgainAt = FrameworkDateTime.now() + recoveryTimeout
          logger.info(show"SSE failed, falling back to WebSocket. Will try SSE again at $tryAgainAt")
          persistedVar.setAndPersist(
            EndpointRealtime.ClientConnectionMode.SSEWithWebSocketFallback(Some(tryAgainAt))
          )
        case EndpointRealtime.ClientConnectionMode.ServerSentEvents |
            EndpointRealtime.ClientConnectionMode.WebSocket =>
          // Manual override, don't change
          ()
      }
    }

    def onSSESuccess(): Unit = {
      persistedVar.underlying.now() match {
        case EndpointRealtime.ClientConnectionMode.SSEWithWebSocketFallback(Some(_)) =>
          // SSE works again, clear the timestamp
          logger.info("SSE connection succeeded, clearing forced WebSocket mode")
          persistedVar.setAndPersist(EndpointRealtime.ClientConnectionMode.SSEWithWebSocketFallback(None))
        case EndpointRealtime.ClientConnectionMode.SSEWithWebSocketFallback(None) |
            EndpointRealtime.ClientConnectionMode.ServerSentEvents |
            EndpointRealtime.ClientConnectionMode.WebSocket =>
          // Already in normal mode or manual override, nothing to do
          ()
      }
    }
  }
}

object EndpointRealtimeStreamBuilder {
  private enum PreferredConnectionMode derives CanEqual, Show {
    case ServerSentEvents
    case WebSocket
  }

  /** Simple fallback handler to WebSockets for when establishing the SSE connection fails.
    *
    * @param logLevel
    *   when None no logging is performed
    */
  def withFallback[F[_], SecurityInput, Input, Output, AuthError, Requirements](
    e: EndpointRealtime[F, SecurityInput, Input, Output, AuthError, Requirements],
    callbacks: RealtimeFallbackCallbacks,
    maxSseFailuresBeforeFallback: Int = 3,
    waitFor: Int => FiniteDuration = OnRealtimeStreamError.defaultWaitFor,
    minTimeWSProbeTakes: FiniteDuration = 1.second,
    probeTimeout: FiniteDuration = 8.seconds,
    logLevel: Option[LogLevel] = Some(LogLevel.Debug),
  )(using
    transportProbe: FrameworkEndpoints.RealtimeTransportProbe
  ): EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] =
    new {
      // Track whether we've notified SSE success for this connection
      private var sseSuccessNotified = false

      private def probeConnectionMode(
        now: () => FrameworkDateTime,
        withCredentials: Boolean,
      )(using baseUri: AppBaseUri): IO[PreferredConnectionMode] = {
        val timestamp = now()
        val (tracingName, tracingValue) = FrameworkHeaders.`X-Request-Started-At`(timestamp)
        val sseUri =
          transportProbe.realtimeTransportProbe.sse
            .toReq((), timestamp)
            .uri
            .addParam(tracingName, tracingValue)
            .toString
        val wsUri = transportProbe.realtimeTransportProbe.webSocketAsSSE
          .toReq((), timestamp)
          .uri
          .addParam(tracingName, tracingValue)
          .toString

        val sseOptions = scala.scalajs.js.Dynamic
          .literal(withCredentials = withCredentials)
          .asInstanceOf[EventSourceInit]

        val sseOutcomeIO =
          EventStream
            .fromDomEventSourceEither(EventSource(sseUri, sseOptions))
            .map(_.toOption.as(PreferredConnectionMode.ServerSentEvents))
            .toIO

        val wsOutcomeIO = EventStream
          .fromWebSocketEither(WebSocket(wsUri))
          .map(_.toOption.as(PreferredConnectionMode.WebSocket))
          .toIO
          .flatMap {
            case some @ Some(_) => IO.pure(some).takeAtLeast(minTimeWSProbeTakes)
            case None           => IO.pure(Option.empty[PreferredConnectionMode])
          }

        val io = IO
          .raceSome(sseOutcomeIO, wsOutcomeIO)
          .flatTap {
            case Some(mode) =>
              logLevel match {
                case None        => IO.unit
                case Some(level) => IO(log.at(level, show"SSE/WS tryout succeeded for $mode for ${e.showShort}"))
              }
            case None => IO.unit
          }
          .flatMap {
            case None =>
              IO {
                log.warning(show"SSE/WS tryout failed for both transports, defaulting to SSE for ${e.showShort}")
                PreferredConnectionMode.ServerSentEvents
              }
            case Some(mode) =>
              IO.pure(mode)
          }
          .timeoutTo(
            probeTimeout,
            IO {
              log.warning(
                show"SSE/WS tryout timed out in ${probeTimeout.prettyForDebug}, defaulting to SSE for ${e.showShort}"
              )
              PreferredConnectionMode.ServerSentEvents
            },
          )

        io
      }

      private def sseStreamWithFallback(
        securityParams: SecurityInput,
        params: Input,
        now: () => FrameworkDateTime,
        reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]],
        withCredentials: Boolean,
      )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
        val sseReconnectOnError = new OnRealtimeStreamError[SecurityInput, Input, MessageEvent] {
          override def onMessage(msg: MessageEvent): Unit = {
            // First successful SSE message - notify callback
            if (!sseSuccessNotified) {
              sseSuccessNotified = true
              callbacks.onSSESuccess()
            }
            reconnectOnError.foreach(_.onMessage(msg))
          }

          override def onError(
            uri: Uri,
            error: Event,
            connectionIndex: Int,
            securityParams: SecurityInput,
            params: Input,
          )(using
            DefinedAt
          ): OnErrorAction[SecurityInput, Input] = {
            // connectionIndex: first failure is 0, then 1, ...
            val failuresSoFar = connectionIndex + 1

            val delay = waitFor(connectionIndex)

            def delayedWsStream = {
              // Notify fallback when switching to WS
              callbacks.onFallbackToWebSocket()
              EventStream
                .delay(delay.toMillis.toIntClamped)
                .flatMapSwitch(_ =>
                  e.webSocketAsSSE.toWsAsSSEStream.raw(securityParams, params, now, reconnectOnError, withCredentials)
                )
            }

            reconnectOnError match {
              case None =>
                log.info(
                  show"withFallback: reconnectOnError is None, reconnecting with WS in ${delay.prettyForDebug}"
                )
                OnRealtimeStreamError.OnErrorAction.ReconnectWith(delayedWsStream)
              case Some(_) if failuresSoFar >= maxSseFailuresBeforeFallback =>
                log.info(
                  show"withFallback: failure at connection index $connectionIndex, " +
                    show"reconnecting with WS in ${delay.prettyForDebug}"
                )
                OnRealtimeStreamError.OnErrorAction.ReconnectWith(delayedWsStream)
              case Some(reconnectOnError) =>
                reconnectOnError.onError(uri, error, connectionIndex, securityParams, params)
            }
          }
        }

        e.sse.toSSEStream.raw(securityParams, params, now, Some(sseReconnectOnError), withCredentials = withCredentials)
      }

      override def raw(
        securityParams: SecurityInput,
        params: Input,
        now: () => FrameworkDateTime,
        reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]],
        withCredentials: Boolean,
      )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
        sseSuccessNotified = false

        EventStream
          .fromFuture(probeConnectionMode(now, withCredentials).unsafeToFuture())
          .flatMapSwitch {
            case PreferredConnectionMode.ServerSentEvents =>
              callbacks.onSSESuccess()
              sseStreamWithFallback(securityParams, params, now, reconnectOnError, withCredentials)
            case PreferredConnectionMode.WebSocket =>
              callbacks.onFallbackToWebSocket()
              e.webSocketAsSSE.toWsAsSSEStream.raw(securityParams, params, now, reconnectOnError, withCredentials)
          }
      }
    }
}
