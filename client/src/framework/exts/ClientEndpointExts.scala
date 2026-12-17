package framework.exts

import com.raquo.airstream.custom.CustomSource
import framework.api.FrameworkHeaders
import framework.api.FrameworkEndpoints
import framework.data.{AppBaseUri, EndpointRealtime, FrameworkDateTime, LongPollResponse}
import framework.prelude.sttpClientInterpreter
import framework.sourcecode.DefinedAt
import framework.tapir.capabilities.ServerSentEvents
import framework.utils.{
  EndpointRealtimeStreamBuilder,
  LongPollConnection,
  NetworkError,
  NetworkOrEndpointError,
  PrettyPrintDuration,
  RealtimeFallbackCallbacks,
}
import org.scalajs.dom.{Event, EventSource, EventSourceInit, MessageEvent, WebSocket}
import sttp.capabilities.WebSockets
import sttp.capabilities.fs2.Fs2Streams
import sttp.client3.Request
import sttp.model.Uri
import sttp.tapir.{DecodeResult, Endpoint, PublicEndpoint}

import scala.annotation.targetName
import scala.concurrent.duration.*
import scala.scalajs.js.JSON

extension [Input, Error, Output, Requirements](e: PublicEndpoint[Input, Error, Output, Requirements]) {
  def toReq(params: Input, now: FrameworkDateTime)(using
    baseUri: AppBaseUri
  ): Request[Either[NetworkOrEndpointError[Error], Output], Requirements] = {
    sttpClientInterpreter
      .toRequest[Input, Error, Output, Requirements](e, Some(baseUri.uri))
      .apply(params)
      .withClientRequestTracing(now)
      .mapResponse {
        case failure: DecodeResult.Failure =>
          Left(NetworkOrEndpointError.NetworkError(NetworkError.DecodeError(failure)))
        case DecodeResult.Value(Left(error))   => Left(NetworkOrEndpointError.EndpointError(error))
        case DecodeResult.Value(Right(output)) => Right(output)
      }
  }
}

/** Public infallible endpoint extensions. */
extension [Input, Output, Requirements](e: PublicEndpoint[Input, Nothing, Output, Requirements]) {
  @targetName("toReqPublicInfallible")
  def toReq(params: Input, now: FrameworkDateTime)(using
    baseUri: AppBaseUri
  ): Request[Either[NetworkError, Output], Requirements] = {
    sttpClientInterpreter
      .toRequest[Input, Nothing, Output, Requirements](e, Some(baseUri.uri))
      .apply(params)
      .withClientRequestTracing(now)
      .mapResponse {
        case failure: DecodeResult.Failure => Left(NetworkError.DecodeError(failure): NetworkError)
        case DecodeResult.Value(either)    => either
      }
  }
}

extension [SecurityInput, Input, Output, AuthError, Requirements](
  e: Endpoint[SecurityInput, Input, AuthError, Output, Requirements]
) {
  def toReq(
    securityParams: SecurityInput,
    params: Input,
    now: FrameworkDateTime,
  )(using baseUri: AppBaseUri): Request[Either[NetworkOrEndpointError[AuthError], Output], Requirements] = {
    sttpClientInterpreter
      .toSecureRequest(e, Some(baseUri.uri))
      .apply(securityParams)
      .apply(params)
      .withClientRequestTracing(now)
      .mapResponse {
        case failure: DecodeResult.Failure =>
          Left(NetworkOrEndpointError.NetworkError(NetworkError.DecodeError(failure)))
        case DecodeResult.Value(Left(error))   => Left(NetworkOrEndpointError.EndpointError(error))
        case DecodeResult.Value(Right(output)) => Right(output)
      }
  }

  /** [[toReq]] with the current time. */
  def toReqNow(securityParams: SecurityInput, params: Input)(using
    AppBaseUri
  ): SyncIO[Request[Either[NetworkOrEndpointError[AuthError], Output], Requirements]] =
    FrameworkDateTime.nowIO.map(e.toReq(securityParams, params, _))
}

trait OnRealtimeStreamError[SecurityInput, Input, -Message] { self =>

  /** When the stream receives a message, it is passed to this method.
    *
    * The rationale is that advanced stream handlers may want to do something with the message, for example a chat
    * client may only want to request unread messages from the server.
    */
  def onMessage(msg: Message): Unit

  /** Called when an error occurs.
    *
    * @param uri
    *   the [[Uri]] for which the failure occurred
    * @param connectionIndex
    *   the index of the connection that failed. Starts from 0.
    * @return
    *   the new [[SecurityInput]] and [[Input]] to use for the next request, and the time to wait before trying again.
    */
  def onError(
    uri: Uri,
    error: Event,
    connectionIndex: Int,
    securityInput: SecurityInput,
    input: Input,
  )(using
    DefinedAt
  ): OnRealtimeStreamError.OnErrorAction[SecurityInput, Input]

  /** Allows you to transform the type of the message. */
  def withOnMessage[Message1](f: Message1 => Unit): OnRealtimeStreamError[SecurityInput, Input, Message1] = new {
    override def onMessage(msg: Message1): Unit = f(msg)

    override def onError(
      uri: Uri,
      error: Event,
      connectionIndex: Int,
      securityInput: SecurityInput,
      input: Input,
    )(using DefinedAt) = self.onError(
      uri = uri,
      error = error,
      connectionIndex = connectionIndex,
      securityInput = securityInput,
      input = input,
    )
  }
}
object OnRealtimeStreamError {
  enum OnErrorAction[+SecurityInput, +Input] derives CanEqual {
    case ReconnectAfter(securityInput: SecurityInput, input: Input, after: FiniteDuration)
    case ReconnectWith(stream: EventStream[MessageEvent])
    case Stop
  }

  /** Just reconnects on error to the same endpoint. */
  def default[SecurityInput, Input, Message]: OnRealtimeStreamError[SecurityInput, Input, Message] = new {
    override def onMessage(msg: Message): Unit = {}

    override def onError(
      uri: Uri,
      error: Event,
      connectionIndex: Int,
      securityInput: SecurityInput,
      input: Input,
    )(using DefinedAt) = defaultOnError(
      uri = uri,
      error = error,
      connectionIndex = connectionIndex,
      securityInput = securityInput,
      input = input,
    )
  }

  /** Stores the last message received and uses that to determine the next request when the error occurs. */
  def keepingLastMessage[SecurityInput, Input, Message, StoredContents](
    onMessage: (Option[StoredContents], Message) => Option[StoredContents],
    onError: (
      Uri,
      Event,
      Int,
      SecurityInput,
      Input,
      Option[StoredContents],
    ) => DefinedAt ?=> OnRealtimeStreamError.OnErrorAction[
      SecurityInput,
      Input,
    ],
    clearContentsOnError: Boolean = false,
  ): OnRealtimeStreamError[SecurityInput, Input, Message] = {
    val _onMessage = onMessage
    val _onError = onError

    new {
      private var _contents: Option[StoredContents] = None

      override def onMessage(msg: Message): Unit = {
        _contents = _onMessage(_contents, msg)
      }

      override def onError(
        uri: Uri,
        error: Event,
        connectionIndex: Int,
        securityInput: SecurityInput,
        input: Input,
      )(using DefinedAt) = {
        val result = _onError(uri, error, connectionIndex, securityInput, input, _contents)
        if (clearContentsOnError) _contents = None
        result
      }
    }
  }

  def defaultWaitFor(index: Int): FiniteDuration =
    500.millis + index.seconds

  def defaultOnError[SecurityInput, Input](
    uri: Uri,
    error: Event,
    connectionIndex: Int,
    securityInput: SecurityInput,
    input: Input,
  )(using definedAt: DefinedAt): OnRealtimeStreamError.OnErrorAction.ReconnectAfter[SecurityInput, Input] = {
    given PrettyPrintDuration.Strings = PrettyPrintDuration.Strings.EnglishShortNoSpaces
    val waitingFor = defaultWaitFor(connectionIndex)

    log.error(
      s"Error in SSE stream (url=$uri, index=$connectionIndex), waiting for ${waitingFor.prettyForDebug} " +
        s"before reconnecting.",
      s"[securityInput=$securityInput]",
      s"[input=$input]",
      "error=",
      error,
    )

    OnRealtimeStreamError.OnErrorAction.ReconnectAfter(securityInput, input, waitingFor)
  }
}

extension [SecurityInput, Input, Output, AuthError, Requirements](
  e: Endpoint[SecurityInput, Input, AuthError, Output, Requirements & ServerSentEvents]
) {
  def toSSEStream: EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] = new {
    override def raw(
      securityParams: SecurityInput,
      params: Input,
      now: () => FrameworkDateTime = FrameworkDateTime.now,
      reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]] = Some(
        OnRealtimeStreamError.default[SecurityInput, Input, MessageEvent]
      ),
      withCredentials: Boolean = false,
    )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
      val options = js.Dynamic.literal(withCredentials = withCredentials).asInstanceOf[EventSourceInit]

      def createEventSource(uri: Uri) = {
        val uriStr = uri.toString
        log.debug(s"Creating SSE stream for $uri, options=", options)
        EventSource(uriStr, options)
      }

      def createUri(securityParams: SecurityInput, params: Input) = {
        val timestamp = now()
        val (name, value) = FrameworkHeaders.`X-Request-Started-At`(timestamp)
        e.toReq(securityParams, params, timestamp)
          .uri
          // Add the client tracing as a query parameter because SSE requests do not support custom headers
          .addParam(name, value)
      }

      rawImpl(
        securityParams,
        params,
        reconnectOnError,
        createUri,
        uri => EventStream.fromDomEventSource(createEventSource(uri)),
        uri => EventStream.fromDomEventSourceEither(createEventSource(uri)),
      )
    }
  }
}
extension [F[_], SecurityInput, Input, Output, AuthError, Requirements](
  e: Endpoint[SecurityInput, Input, AuthError, fs2.Stream[F, Output], Requirements & Fs2Streams[F] & WebSockets]
) {

  /** Connects to [[EndpointRealtime.webSocketAsSSE]]. */
  def toWsAsSSEStream: EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] = new {
    override def raw(
      securityParams: SecurityInput,
      params: Input,
      now: () => FrameworkDateTime = FrameworkDateTime.now,
      reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]] = Some(
        OnRealtimeStreamError.default[SecurityInput, Input, MessageEvent]
      ),
      withCredentials: Boolean = false,
    )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
      def createWebSocket(uri: Uri) = {
        val uriStr = uri.toString
        log.debug(s"Creating WS stream for $uri")
        WebSocket(uriStr)
      }

      def createUri(securityParams: SecurityInput, params: Input) = {
        val timestamp = now()
        val (name, value) = FrameworkHeaders.`X-Request-Started-At`(timestamp)
        e.toReq(securityParams, params, timestamp)
          .uri
          // Add the client tracing as a query parameter because WS requests do not support custom headers
          .addParam(name, value)
      }

      rawImpl(
        securityParams,
        params,
        reconnectOnError,
        createUri,
        uri => EventStream.fromWebSocket(createWebSocket(uri)),
        uri => EventStream.fromWebSocketEither(createWebSocket(uri)),
      )
    }
  }
}

extension [SecurityInput, Input, AuthError, Requirements](
  e: Endpoint[SecurityInput, Input, AuthError, LongPollResponse, Requirements]
) {

  /** Connects to [[EndpointRealtime.longPoll]].
    *
    * A reconnect (see [[OnRealtimeStreamError]]) starts a new long-polling session.
    */
  def toLongPollAsSSEStream[Output]: EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] = new {
    override def raw(
      securityParams: SecurityInput,
      params: Input,
      now: () => FrameworkDateTime = FrameworkDateTime.now,
      reconnectOnError: Option[OnRealtimeStreamError[SecurityInput, Input, MessageEvent]] = Some(
        OnRealtimeStreamError.default[SecurityInput, Input, MessageEvent]
      ),
      withCredentials: Boolean = false,
    )(using baseUri: AppBaseUri, definedAt: DefinedAt): EventStream[MessageEvent] = {
      def createUri(securityParams: SecurityInput, params: Input) =
        e.toReq(securityParams, params, now()).uri

      def createConnection(uri: Uri)(onEvent: MessageEvent => Unit, onEnd: Event => Unit) = {
        log.debug(s"Creating long-polling stream for $uri")
        LongPollConnection(
          uri,
          prepareUri = LongPollConnection.withClientRequestTracing(_, now),
          withCredentials = withCredentials,
          retryDelays = LongPollConnection.defaultRetryDelays,
          onEvent = onEvent,
          onEnd = onEnd,
        )
      }

      rawImpl(
        securityParams,
        params,
        reconnectOnError,
        createUri,
        uri => EventStream.fromLongPoll(createConnection(uri)),
        uri => EventStream.fromLongPollEither(createConnection(uri)),
      )
    }
  }
}

extension [F[_], SecurityInput, Input, Output, AuthError, Requirements](
  e: EndpointRealtime[F, SecurityInput, Input, Output, AuthError, Requirements]
) {

  /** Returns the builder for the specified transport. */
  def toRealtimeStream(
    transport: EndpointRealtime.Transport
  ): EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] =
    transport match {
      case EndpointRealtime.Transport.ServerSentEvents => e.sse.toSSEStream
      case EndpointRealtime.Transport.WebSocket        => e.webSocketAsSSE.toWsAsSSEStream
      case EndpointRealtime.Transport.LongPolling      => e.longPoll.toLongPollAsSSEStream[Output]
    }

  /** Returns the builder for the specified mode. */
  def toRealtimeStream(
    mode: EndpointRealtime.ClientConnectionMode
  )(using
    callbacks: RealtimeFallbackCallbacks,
    transportProbe: FrameworkEndpoints.RealtimeTransportProbe,
  ): EndpointRealtimeStreamBuilder[SecurityInput, Input, Output] =
    mode match {
      case EndpointRealtime.ClientConnectionMode.ServerSentEvents =>
        e.toRealtimeStream(EndpointRealtime.Transport.ServerSentEvents)
      case EndpointRealtime.ClientConnectionMode.WebSocket =>
        e.toRealtimeStream(EndpointRealtime.Transport.WebSocket)
      case EndpointRealtime.ClientConnectionMode.LongPolling =>
        e.toRealtimeStream(EndpointRealtime.Transport.LongPolling)
      case EndpointRealtime.ClientConnectionMode.Auto(pinned) =>
        // Auto mode: probe the transports (unless pinned) and then use the selected one, falling back if it fails.
        EndpointRealtimeStreamBuilder.withFallback(e, callbacks, pinned)
    }
}
