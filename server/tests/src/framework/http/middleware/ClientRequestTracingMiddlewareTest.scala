package framework.http.middleware

import cats.data.{Kleisli, OptionT}
import cats.effect.IO
import framework.api.FrameworkHeaders
import framework.utils.FrameworkTestSuite
import org.http4s.*
import org.http4s.headers.Accept
import org.http4s.implicits.*
import org.typelevel.otel4s.trace.TracerProvider

import scala.concurrent.duration.*

class ClientRequestTracingMiddlewareTest extends FrameworkTestSuite {
  private val name = FrameworkHeaders.`X-Request-Started-At`.Name
  private val startedAt = "1797512950749"

  /** Responds with the query string that the service sees. */
  private val echoQuery: HttpRoutes[IO] = Kleisli { req =>
    OptionT.liftF(IO.pure(Response[IO](Status.Ok).withEntity(req.uri.query.renderString)))
  }

  private given TracerProvider[IO] = TracerProvider.noop

  private def run(req: Request[IO]): IO[(Status, String)] =
    ClientRequestTracingMiddleware[IO](maxDriftFromCurrentTime = 1.minute, spanName = _.uri.path.renderString).flatMap {
      middleware =>
      middleware(echoQuery).orNotFound.run(req).flatMap(response => response.as[String].map((response.status, _)))
    }

  test("a regular request with the header") {
    run(Request[IO](uri = uri"/api/x?a=1").putHeaders(Header.Raw(org.typelevel.ci.CIString(name), startedAt)))
      .assertEquals((Status.Ok, "a=1"))
  }

  test("a regular request with the query parameter instead of the header (long polling)") {
    run(Request[IO](uri = uri"/api/x/longPoll".withQueryParam("a", "1").withQueryParam(name, startedAt)))
      .assertEquals((Status.Ok, "a=1"))
  }

  test("a regular request without the header and the query parameter") {
    run(Request[IO](uri = uri"/api/x?a=1")).map(_._1).assertEquals(Status.BadRequest)
  }

  test("an SSE request with the query parameter") {
    run(
      Request[IO](uri = uri"/api/x".withQueryParam(name, startedAt))
        .putHeaders(Accept(MediaType.`text/event-stream`))
    ).assertEquals((Status.Ok, ""))
  }
}
