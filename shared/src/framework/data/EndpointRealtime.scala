package framework.data

import framework.prelude.*
import cats.effect.IO
import framework.tapir.capabilities.ServerSentEvents
import sttp.capabilities.WebSockets
import sttp.capabilities.fs2.Fs2Streams
import sttp.tapir.Endpoint
import cats.effect.Concurrent
import cats.Show
import cats.data.NonEmptyVector
import scala.concurrent.duration.*

/** An endpoint that streams events from the server, via SSE, WebSocket or long polling.
  *
  * @param longPoll
  *   the long-polling alternative. Its query parameters are described by [[LongPollRequest]].
  * @param outputCodec
  *   encodes the events, the same way for all transports.
  */
case class EndpointRealtime[F[_]: Concurrent, SecurityInput, Input, Output, AuthError, -Requirements](
  sse: Endpoint[SecurityInput, Input, AuthError, Output, Requirements & ServerSentEvents],
  webSocket: Endpoint[
    SecurityInput,
    Input,
    AuthError,
    fs2.Pipe[F, Nothing, Output],
    Requirements & Fs2Streams[F] & WebSockets,
  ],
  longPoll: Endpoint[SecurityInput, Input, AuthError, LongPollResponse, Requirements],
  outputCodec: TapirCodec[String, Output, TapirCodecFormat.Json],
) {

  /** [[webSocket]] adapted to have the same output as [[sse]]. */
  val webSocketAsSSE: Endpoint[
    SecurityInput,
    Input,
    AuthError,
    fs2.Stream[F, Output],
    Requirements & Fs2Streams[F] & WebSockets,
  ] = webSocket.mapOut(pipe => pipe(fs2.Stream.empty))(outputStream =>
    inputStream => inputStream.mergeHaltBoth(outputStream)
  )

  def showShort =
    show"EndpointRealtime(${sse.showShort}, ${webSocket.showShort}, ${longPoll.showShort})"
  override def toString(): String = showShort
}
object EndpointRealtime {

  /** A way to receive server-sent events. */
  enum Transport derives CanEqual, CirceCodec {
    case ServerSentEvents
    case WebSocket
    case LongPolling

    /** The transport to try when this one does not work, [[None]] if this is the last resort. */
    def fallback: Option[Transport] = this match {
      case ServerSentEvents => Some(WebSocket)
      case WebSocket        => Some(LongPolling)
      case LongPolling      => None
    }
  }
  object Transport {
    given Show[Transport] = Show.fromToString
  }

  enum ClientConnectionMode derives CanEqual, CirceCodec {

    /** Connect via SSE. */
    case ServerSentEvents

    /** Connect via WebSocket. */
    case WebSocket

    /** Connect via long polling. */
    case LongPolling

    /** Probe which transports work and use the best one, falling back SSE → WebSocket → long polling if the connection
      * keeps failing.
      *
      * @param pinned
      *   If set, skips probing and starts with the pinned transport until the specified time. [[None]] means normal
      *   behavior (probe first).
      */
    case Auto(pinned: Option[ClientConnectionMode.Pinned] = None)
  }
  object ClientConnectionMode {
    given Show[ClientConnectionMode] = Show.fromToString

    /** The default recovery timeout after which the transports will be probed again. */
    val defaultRecoveryTimeout: FiniteDuration = 1.hour

    /** @see [[ClientConnectionMode.Auto]] */
    final case class Pinned(transport: Transport, until: FrameworkDateTime) derives CanEqual, CirceCodec
  }

  /** Simplified enum for UI selection, without the parameters. */
  enum ClientConnectionModeKind derives CanEqual {
    case ServerSentEvents
    case WebSocket
    case LongPolling
    case Auto

    def toMode: ClientConnectionMode = this match {
      case ServerSentEvents => ClientConnectionMode.ServerSentEvents
      case WebSocket        => ClientConnectionMode.WebSocket
      case LongPolling      => ClientConnectionMode.LongPolling
      case Auto             => ClientConnectionMode.Auto()
    }
  }
  object ClientConnectionModeKind {
    given Show[ClientConnectionModeKind] = Show.fromToString

    val neValues: NonEmptyVector[ClientConnectionModeKind] = NonEmptyVector.fromVectorUnsafe(Vector(values*))

    def fromMode(mode: ClientConnectionMode): ClientConnectionModeKind = mode match {
      case ClientConnectionMode.ServerSentEvents => ServerSentEvents
      case ClientConnectionMode.WebSocket        => WebSocket
      case ClientConnectionMode.LongPolling      => LongPolling
      case ClientConnectionMode.Auto(_)          => Auto
    }
  }
}
