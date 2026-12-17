package framework.longpoll

import cats.effect.std.SecureRandom
import cats.effect.{Async, Deferred, Ref, Resource}
import cats.syntax.all.*
import framework.data.{LongPollCursor, LongPollEndReason, LongPollSessionId}
import framework.longpoll.LongPollingSessionStore.{AppendResult, Config, ReadResult}

import scala.concurrent.duration.FiniteDuration

/** A [[LongPollingSessionStore]] that keeps the sessions in the memory of this process.
  *
  * Only suitable when there is a single server instance, or when a load balancer routes all requests of a client to the
  * same instance. A restart loses all sessions, and clients start new ones.
  */
object InMemoryLongPollingSessionStore {
  private final case class Session[F[_]](
    owner: LongPollOwner,
    producer: LongPollInstanceId,
    events: Vector[(LongPollCursor, String)],
    lastCursor: Long,
    ended: Option[LongPollEndReason],
    expiresAt: FiniteDuration,
    leaseExpiresAt: FiniteDuration,
    changed: Deferred[F, Unit],
  ) {
    def isAlive(now: FiniteDuration): Boolean = expiresAt > now
  }

  def apply[F[_]: Async](config: Config): F[LongPollingSessionStore[F]] =
    for {
      random <- SecureRandom.javaSecuritySecureRandom[F]
      ref <- Ref.of[F, Map[LongPollSessionId, Session[F]]](Map.empty)
    } yield new Impl(config, random, ref)

  private class Impl[F[_]: Async](
    config: Config,
    random: SecureRandom[F],
    ref: Ref[F, Map[LongPollSessionId, Session[F]]],
  ) extends LongPollingSessionStore[F] {
    private val now: F[FiniteDuration] = Async[F].monotonic

    /** Modifies an alive session, completing the old [[Session.changed]] if `notify` is true. */
    private def modifyAlive[A](id: LongPollSessionId)(ifMissing: => A)(
      f: (Session[F], FiniteDuration, Deferred[F, Unit]) => (Option[Session[F]], A, Boolean)
    ): F[A] =
      for {
        now <- now
        next <- Deferred[F, Unit]
        (result, toComplete) <- ref.modify { sessions =>
          sessions.get(id).filter(_.isAlive(now)) match {
            case None => (sessions, (ifMissing, None))
            case Some(session) =>
              val (maybeUpdated, result, notify) = f(session, now, next)
              val updatedSessions = maybeUpdated.fold(sessions)(sessions.updated(id, _))
              (updatedSessions, (result, Option.when(notify)(session.changed)))
          }
        }
        _ <- toComplete.traverse_(_.complete(()))
      } yield result

    override def create(owner: LongPollOwner, producer: LongPollInstanceId): F[LongPollSessionId] =
      for {
        id <- LongPollIds.newSessionId(random)
        now <- now
        changed <- Deferred[F, Unit]
        session = Session(
          owner = owner,
          producer = producer,
          events = Vector.empty,
          lastCursor = 0,
          ended = None,
          expiresAt = now + config.idleTimeout,
          leaseExpiresAt = now + config.leaseTimeout,
          changed = changed,
        )
        // Drop the expired sessions while we are at it.
        _ <- ref.update(_.filter { case (_, session) => session.isAlive(now) }.updated(id, session))
      } yield id

    override def append(id: LongPollSessionId, events: Vector[String]): F[AppendResult] =
      modifyAlive(id)(AppendResult.Gone) { (session, _, next) =>
        session.ended match {
          case Some(_) => (None, AppendResult.Gone, false)
          case None if session.events.size + events.size > config.maxBufferedEvents =>
            (None, AppendResult.Overflow, false)
          case None =>
            val withCursors = events.zipWithIndex.map { case (event, idx) =>
              (LongPollCursor(session.lastCursor + 1 + idx), event)
            }
            val updated = session.copy(
              events = session.events ++ withCursors,
              lastCursor = session.lastCursor + events.size,
              changed = next,
            )
            (Some(updated), AppendResult.Appended, true)
        }
      }

    override def end(id: LongPollSessionId, reason: LongPollEndReason): F[Unit] =
      modifyAlive(id)(()) { (session, _, next) =>
        session.ended match {
          case Some(_) => (None, (), false)
          case None    => (Some(session.copy(ended = Some(reason), changed = next)), (), true)
        }
      }

    override def renewLease(id: LongPollSessionId, producer: LongPollInstanceId): F[Boolean] =
      modifyAlive(id)(false) { (session, now, _) =>
        if (session.ended.isDefined || session.producer != producer) (None, false, false)
        else (Some(session.copy(leaseExpiresAt = now + config.leaseTimeout)), true, false)
      }

    override def read(id: LongPollSessionId, owner: LongPollOwner, ack: Option[LongPollCursor]): F[ReadResult] =
      modifyAlive(id)(ReadResult.NotFound) { (session, now, _) =>
        if (session.owner != owner) (None, ReadResult.NotFound, false)
        else {
          val events = ack.fold(session.events)(ack => session.events.dropWhile { case (cursor, _) => cursor <= ack })
          val ended = session.ended.orElse(
            Option.when(session.leaseExpiresAt <= now)(LongPollEndReason.ProducerLost)
          )
          val updated = session.copy(events = events, ended = ended, expiresAt = now + config.idleTimeout)
          (Some(updated), ReadResult.Found(events, ended), false)
        }
      }

    override def changes(id: LongPollSessionId): Resource[F, F[Unit]] =
      Resource.eval(ref.get.map(_.get(id).fold(Async[F].unit)(_.changed.get)))
  }
}

/** Generates identifiers for long-polling. */
object LongPollIds {

  /** 128 bits from a cryptographically secure random source, hex-encoded. */
  def newSessionId[F[_]: cats.Functor](random: SecureRandom[F]): F[LongPollSessionId] =
    random.nextBytes(16).map(bytes => LongPollSessionId(bytes.map(b => f"$b%02x").mkString))
}
