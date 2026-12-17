package framework.utils

import framework.http.middleware.GetCurrentRequest
import org.http4s.ContextRoutes
import org.http4s.server.websocket.WebSocketBuilder2
import cats.Monad
import cats.syntax.all.*
import sttp.tapir.server.http4s.Http4sServerInterpreter
import scala.reflect.ClassTag
import sttp.tapir.server.ServerEndpoint
import sttp.capabilities.fs2.Fs2Streams
import sttp.tapir.server.http4s.Context as TapirHttp4sContext
import sttp.capabilities.WebSockets
import scala.annotation.targetName
import sttp.tapir.Endpoint
import sttp.tapir.server.http4s.RichHttp4sEndpoint
import sttp.tapir.typelevel.ParamConcat
import framework.api.FrameworkHeaders
import framework.data.{EndpointRealtime, LongPollRequest, LongPollResponse}
import framework.longpoll.{LongPollPrincipalKey, LongPolling}
import sttp.monad.MonadError
import sttp.tapir.EndpointServerLogicOps
import framework.tapir.capabilities.ServerSentEvents

/** Helper trait for creating routes from endpoints.
  *
  * Example:
  * {{{
  * import framework.utils.{ServerRouter as FrameworkServerRouter}
  *
  * class ServerRouter(using Transactor[IO]) extends FrameworkServerRouter[ServerContext] {
  *    override def routes(
  *      builder: FrameworkServerRouter.Route.Builder[ServerContext, IO]
  *    )(using getRequest: GetCurrentRequest[IO]): FrameworkServerRouter.Routes[ServerContext, IO] = {
  *      FrameworkServerRouter.Routes(
  *        Vector(
  *          builder.endpoint.regular(Endpoints.Users.me)(
  *            _
  *              .serverSecurityLogicPure(app.auth.Authenticator.authenticated)
  *              .serverLogicSuccess(app.endpoints.UsersMe.apply)
  *          ),
  *          builder.endpoint.realtime(Endpoints.AppUpdates.unauthenticated)(
  *            toSSE = _.toSSEJson[IO](sseKeepAlive),
  *            build = _.serverLogicSuccessPure(app.endpoints.AppUpdates.forUnauthenticated),
  *          ),
  *        )
  *      )
  *    }
  * }
  * }}}
  */
trait ServerRouter[Context] {
  export org.http4s.ContextRoutes
  export sttp.tapir.server.http4s.{Http4sServerInterpreter, RichHttp4sEndpoint}

  /** Creates routes that depend on the [[Context]]. */
  def routes(builder: ServerRouter.Route.Builder[Context, IO])(using
    getRequest: GetCurrentRequest[IO]
  ): ServerRouter.Routes[Context, IO]
}
object ServerRouter {
  case class Route[Context, F[_]](
    regular: Option[ContextRoutes[Context, F]],
    webSocket: Option[WebSocketBuilder2[F] => ContextRoutes[Context, F]],
  )
  object Route {
    def both[Context, F[_]](
      regular: ContextRoutes[Context, F],
      webSocket: WebSocketBuilder2[F] => ContextRoutes[Context, F],
    ): Route[Context, F] =
      apply(Some(regular), Some(webSocket))

    def regular[Context, F[_]](regular: ContextRoutes[Context, F]): Route[Context, F] =
      apply(Some(regular), webSocket = None)

    def webSocket[Context, F[_]](webSocket: WebSocketBuilder2[F] => ContextRoutes[Context, F]): Route[Context, F] =
      apply(regular = None, Some(webSocket))

    def builderFor[Context, F[_]](interpreter: Http4sServerInterpreter[F], longPolling: LongPolling[F])(using
      ClassTag[Context]
    ): Builder[Context, F] = Builder(interpreter, longPolling)

    /** @param longPolling
      *   serves the long-polling alternatives of [[endpoint.realtime]].
      */
    class Builder[Context, F[_]](
      val serverInterpreter: Http4sServerInterpreter[F],
      val longPolling: LongPolling[F],
    )(using ClassTag[Context]) { self =>

      /** Creates a regular route. */
      def regular(se: ServerEndpoint[Fs2Streams[F] & TapirHttp4sContext[Context], F]): Route[Context, F] =
        Route.regular(serverInterpreter.toContextRoutes(se))

      /** Creates a websocket route. */
      def webSocket(
        se: ServerEndpoint[Fs2Streams[F] & TapirHttp4sContext[Context] & WebSockets, F]
      ): Route[Context, F] =
        Route.webSocket(serverInterpreter.toContextWebSocketRoutes(se))

      /** Creates a [[Route]] from an endpoint. */
      object endpoint {

        /** Creates a regular route. */
        def regular[SECURITY_INPUT, INPUT, ERROR_OUTPUT, OUTPUT, R](
          endpoint: Endpoint[SECURITY_INPUT, INPUT, ERROR_OUTPUT, OUTPUT, R]
        )(using concat: ParamConcat[INPUT, Context])(
          build: Endpoint[
            SECURITY_INPUT,
            concat.Out,
            ERROR_OUTPUT,
            OUTPUT,
            R & TapirHttp4sContext[Context],
          ] => ServerEndpoint[Fs2Streams[F] & TapirHttp4sContext[Context], F]
        ): Route[Context, F] =
          self.regular(build(endpoint.contextIn[Context]()))

        /** Creates a websocket route. */
        def webSocket[SECURITY_INPUT, INPUT, ERROR_OUTPUT, OUTPUT, R](
          endpoint: Endpoint[SECURITY_INPUT, INPUT, ERROR_OUTPUT, OUTPUT, R]
        )(using inputConcat: ParamConcat[INPUT, Context])(
          build: Endpoint[
            SECURITY_INPUT,
            inputConcat.Out,
            ERROR_OUTPUT,
            OUTPUT,
            R & TapirHttp4sContext[Context],
          ] => ServerEndpoint[Fs2Streams[F] & TapirHttp4sContext[Context] & WebSockets, F]
        ): Route[Context, F] =
          self.webSocket(build(endpoint.contextIn[Context]()))

        /** Creates a server-sent events route with websocket and long-polling alternatives.
          *
          * The long-polling route runs the security logic on every poll, but the server logic only when a new session
          * is started. See [[LongPolling]].
          *
          * Example:
          * ```
          * builder.endpoint.realtime(Endpoints.AppUpdates.unauthenticated)(
          *   toSSE = _.toSSEJson[IO](sseKeepAlive),
          *   build = _.serverLogicSuccessPure(app.endpoints.AppUpdates.forUnauthenticated),
          * )
          * ```
          */
        def realtime[SECURITY_INPUT, INPUT, ERROR_OUTPUT, OUTPUT, R](
          endpoint: EndpointRealtime[F, SECURITY_INPUT, INPUT, OUTPUT, ERROR_OUTPUT, R]
        )(using inputConcat: ParamConcat[INPUT, Context])[PRINCIPAL](
          toSSE: Endpoint[
            SECURITY_INPUT,
            inputConcat.Out,
            ERROR_OUTPUT,
            OUTPUT,
            R & ServerSentEvents & TapirHttp4sContext[Context],
          ] => Endpoint[
            SECURITY_INPUT,
            inputConcat.Out,
            ERROR_OUTPUT,
            Stream[F, OUTPUT],
            R & Fs2Streams[F] & TapirHttp4sContext[Context],
          ],
          build: Endpoint[
            SECURITY_INPUT,
            inputConcat.Out,
            ERROR_OUTPUT,
            Stream[F, OUTPUT],
            R & Fs2Streams[F] & TapirHttp4sContext[Context],
          ] => ServerEndpoint.Full[
            SECURITY_INPUT,
            PRINCIPAL,
            inputConcat.Out,
            ERROR_OUTPUT,
            Stream[F, OUTPUT],
            Fs2Streams[F] & TapirHttp4sContext[Context],
            F,
          ],
        )(using
          principalKey: LongPollPrincipalKey[PRINCIPAL],
          getRequest: GetCurrentRequest[F],
          monad: Monad[F],
        ): Route[Context, F] = {
          val sseServerEndpoint = endpoint.sse.contextIn[Context]().pipe(toSSE).pipe(build)

          val longPollEndpoint =
            endpoint.longPoll
              .contextIn[Context]()
              // Requirements are a phantom type and long polling needs nothing more than SSE does.
              .asInstanceOf[Endpoint[
                SECURITY_INPUT,
                inputConcat.Out,
                ERROR_OUTPUT,
                LongPollResponse,
                Fs2Streams[F] & TapirHttp4sContext[Context],
              ]]
          val longPollServerEndpoint = ServerEndpoint(
            longPollEndpoint,
            sseServerEndpoint.securityLogic,
            logic = (monadError: MonadError[F]) =>
              (principal: PRINCIPAL) =>
                (input: inputConcat.Out) =>
                  for {
                    req <- getRequest.get
                    params = req.uri.query.pairs.map { case (k, v) => (k, v.getOrElse("")) }
                    lpRequest = LongPollRequest.fromQueryParams(k => params.collectFirst { case (`k`, v) => v })
                    owner = LongPolling.owner(
                      principalKey.key(principal),
                      req.uri.path.renderString,
                      params.filterNot { case (k, _) => longPollIgnoredParams.contains(k) },
                    )
                    response <- longPolling.handle(owner, lpRequest)(
                      sseServerEndpoint
                        .logic(monadError)(principal)(input)
                        .map(_.map(_.map(endpoint.outputCodec.encode)))
                    )
                  } yield response,
          )

          Route.both(
            regular = serverInterpreter.toContextRoutes(sseServerEndpoint) <+>
              serverInterpreter.toContextRoutes(longPollServerEndpoint),
            webSocket = endpoint.webSocketAsSSE
              .contextIn[Context]()
              .relaxRequirements[R & Fs2Streams[F] & TapirHttp4sContext[Context]]
              .pipe(build)
              .pipe(serverInterpreter.toContextWebSocketRoutes),
          )
        }

        /** Query parameters that are not a part of the long-polling session's identity. */
        private val longPollIgnoredParams: Set[String] =
          Set(LongPollRequest.SessionParam, LongPollRequest.AckParam, FrameworkHeaders.`X-Request-Started-At`.Name)
      }
    }
  }

  case class Routes[Context, F[_]](
    routes: Vector[Route[Context, F]]
  ) {

    /** Returns [[None]] if there are no regular routes. */
    def regular(using Monad[F]): Option[ContextRoutes[Context, F]] =
      NonEmptyVector.fromVector(routes.flatMap(_.regular)).map(_.reduceK)

    /** Returns [[None]] if there are no web socket routes. */
    def webSocket(using Monad[F]): Option[WebSocketBuilder2[F] => ContextRoutes[Context, F]] =
      routes.flatMap(_.webSocket).reduceLeftOption { (f, g) => builder => f(builder) <+> g(builder) }
  }
}
