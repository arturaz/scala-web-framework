package framework.api

import framework.data.{EndpointRealtime, FrameworkDateTime}
import framework.exts.*
import framework.prelude.{*, given}
import framework.tapir.FrameworkTapir.circeCodec
import sttp.tapir.{endpoint, stringToPath, EndpointInput}

/** Framework-level endpoints that are not domain-specific to the app. */
class FrameworkEndpoints(
  val RootPath: EndpointInput.FixedPath[Unit]
) extends FrameworkEndpoints.RealtimeTransportProbe {

  /** Unauthenticated endpoint the client probes to select the transport (SSE, WebSocket or long polling). */
  val realtimeTransportProbe: EndpointRealtime[IO, Unit, Unit, FrameworkDateTime, Unit, Any] =
    endpoint.get
      .in(RootPath / "framework" / "realtime-transport-probe")
      .realtime[FrameworkDateTime]()
}
object FrameworkEndpoints {
  trait RealtimeTransportProbe {
    def realtimeTransportProbe: EndpointRealtime[IO, Unit, Unit, FrameworkDateTime, Unit, Any]
  }
}
