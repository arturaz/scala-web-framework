package framework.longpoll

import cats.effect.std.{SecureRandom, Supervisor, UUIDGen}
import cats.effect.syntax.all.*
import cats.effect.{Async, Resource}
import cats.syntax.all.*
import framework.data.{LongPollEndReason, LongPollEvent, LongPollRequest, LongPollResponse, LongPollSessionId}
import framework.longpoll.LongPollingSessionStore.{AppendResult, ReadResult}
import framework.prelude.appLogger
import io.circe.Json
import io.circe.parser.parse as parseJson
import scribe.cats.*

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import scala.concurrent.duration.*

/** Serves long-poll requests.
  *
  * The first request of a session starts the endpoint's stream on this instance (the producer), which appends the
  * events to the [[LongPollingSessionStore]]. Every request, on any instance, then waits for the events in the store.
  *
  * The producer stops when the stream finishes, when the client stops polling (the session expires) or when this
  * instance shuts down. In the last case the session ends with [[LongPollEndReason.ProducerLost]] so that the client
  * reconnects at once. If the instance dies without shutting down, the store reports the same once the producer's lease
  * expires.
  */
trait LongPolling[F[_]] {

  /** Handles a single long-poll request.
    *
    * @param owner
    *   see [[LongPollOwner]].
    * @param start
    *   runs the endpoint's logic and returns its encoded events. Only invoked when a new session is started.
    */
  def handle[E](owner: LongPollOwner, request: LongPollRequest)(
    start: F[Either[E, fs2.Stream[F, String]]]
  ): F[Either[E, LongPollResponse]]
}
object LongPolling {

  /** @param holdFor
    *   how long to wait for events before responding with no events. Must be shorter than the timeouts of every proxy
    *   between the client and the server (nginx defaults to 60 seconds, some mobile carriers cut idle connections after
    *   30 seconds).
    * @param batchWindow
    *   after being woken up by an event, how long to wait for more events before responding.
    * @param renewLeaseEvery
    *   how often the producer renews its lease. Must be shorter than [[LongPollingSessionStore.Config.leaseTimeout]].
    */
  final case class Config(
    holdFor: FiniteDuration = 25.seconds,
    batchWindow: FiniteDuration = 50.millis,
    renewLeaseEvery: FiniteDuration = 3.seconds,
  )

  /** Creates the service. Releasing the resource stops all producers of this instance. */
  def resource[F[_]: Async](store: LongPollingSessionStore[F], config: Config): Resource[F, LongPolling[F]] =
    for {
      random <- Resource.eval(SecureRandom.javaSecuritySecureRandom[F])
      instanceId <- Resource
        .eval(UUIDGen.fromSecureRandom(using Async[F], random).randomUUID)
        .map(uuid => LongPollInstanceId(uuid.toString))
      supervisor <- Supervisor[F](await = false)
    } yield new Impl(store, config, instanceId, supervisor)

  /** Computes the [[LongPollOwner]].
    *
    * @param principalKey
    *   identifies the principal, see [[LongPollPrincipalKey]].
    * @param path
    *   the path of the request.
    * @param queryParams
    *   the query parameters of the request, excluding the long-polling ones.
    */
  def owner(principalKey: String, path: String, queryParams: Seq[(String, String)]): LongPollOwner = {
    val params = queryParams.sorted.map { case (k, v) => s"$k=$v" }.mkString("&")
    val digest = MessageDigest.getInstance("SHA-256")
    val bytes = digest.digest(s"$principalKey\n$path\n$params".getBytes(StandardCharsets.UTF_8))
    LongPollOwner(bytes.map(b => f"$b%02x").mkString)
  }

  private class Impl[F[_]: Async](
    store: LongPollingSessionStore[F],
    config: Config,
    instanceId: LongPollInstanceId,
    supervisor: Supervisor[F],
  ) extends LongPolling[F] {
    // Must be a `def` to get the latest applied logger each time.
    private def log = appLogger.f[F]

    override def handle[E](owner: LongPollOwner, request: LongPollRequest)(
      start: F[Either[E, fs2.Stream[F, String]]]
    ): F[Either[E, LongPollResponse]] =
      request.session match {
        case Some(id) =>
          poll(id, owner, request).map(Right(_))

        case None =>
          start.flatMap {
            case Left(err) => Async[F].pure(Left(err))
            case Right(stream) =>
              for {
                id <- store.create(owner, instanceId)
                _ <- supervisor.supervise(produce(id, stream))
                response <- poll(id, owner, request)
              } yield Right(response)
          }
      }

    private def poll(id: LongPollSessionId, owner: LongPollOwner, request: LongPollRequest): F[LongPollResponse] = {
      val read = store.read(id, owner, request.ack)

      def isReady(result: ReadResult): Boolean = result match {
        case ReadResult.NotFound             => true
        case ReadResult.Found(events, ended) => events.nonEmpty || ended.isDefined
      }

      val result = store.changes(id).use { changed =>
        read.flatMap {
          case result if isReady(result) => Async[F].pure(result)
          case _ =>
            changed
              .flatMap(_ => Async[F].sleep(config.batchWindow))
              .timeoutTo(config.holdFor, Async[F].unit)
              .flatMap(_ => read)
        }
      }

      result.map {
        case ReadResult.NotFound =>
          LongPollResponse(id, Vector.empty, Some(LongPollEndReason.NotFound))
        case ReadResult.Found(events, ended) =>
          LongPollResponse(id, events.map { case (cursor, data) => LongPollEvent(cursor, toJson(data)) }, ended)
      }
    }

    /** The events are stored encoded by the endpoint's codec, which for JSON endpoints is valid JSON. */
    private def toJson(data: String): Json =
      parseJson(data).getOrElse(Json.fromString(data))

    private def produce(id: LongPollSessionId, stream: fs2.Stream[F, String]): F[Unit] = {
      val appendAll: F[Option[AppendResult]] =
        stream.chunks
          .evalMap(chunk => store.append(id, chunk.toVector))
          .find {
            case AppendResult.Appended                     => false
            case AppendResult.Overflow | AppendResult.Gone => true
          }
          .compile
          .last

      val run: F[Unit] = appendAll.flatMap {
        case None                        => store.end(id, LongPollEndReason.Completed)
        case Some(AppendResult.Overflow) => store.end(id, LongPollEndReason.Overflow)
        case Some(AppendResult.Gone)     => Async[F].unit
        case Some(AppendResult.Appended) => Async[F].unit // `find` never returns this
      }

      // Completes when the session is gone, which means nobody is polling anymore.
      val renewLease: F[Unit] =
        Async[F]
          .sleep(config.renewLeaseEvery)
          .flatMap(_ => store.renewLease(id, instanceId))
          .iterateWhile(identity)
          .void

      Async[F]
        .race(run, renewLease)
        .void
        .handleErrorWith { err =>
          log
            .error(s"Long-polling producer for session $id failed", err)
            .flatMap(_ => store.end(id, LongPollEndReason.Failed))
        }
        // This instance is shutting down, tell the client to reconnect.
        .onCancel(store.end(id, LongPollEndReason.ProducerLost).handleError(_ => ()))
    }
  }
}
