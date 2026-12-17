package framework.longpoll

import cats.effect.Resource
import framework.data.{LongPollCursor, LongPollEndReason, LongPollSessionId}

import scala.concurrent.duration.*

/** Who may poll a session.
  *
  * A hash of the principal and the request (path and query) that created the session. Every poll must produce the same
  * owner, otherwise the session is reported as [[LongPollEndReason.NotFound]].
  */
final case class LongPollOwner(hash: String) derives CanEqual

/** Identifies the server instance (process) that produces the events for a session. */
final case class LongPollInstanceId(value: String) derives CanEqual

/** Stores long-polling sessions: the events that were produced but not yet acknowledged by the client, and who produces
  * them.
  *
  * The store is the only state that is shared between server instances, so with a shared implementation (e.g. Redis)
  * the client can poll any instance, regardless of which instance produces the events. Events are stored already
  * encoded, so one store serves all endpoints.
  *
  * Sessions expire after [[LongPollingSessionStore.Config.idleTimeout]] without a [[read]].
  */
trait LongPollingSessionStore[F[_]] {

  /** Creates a new session whose events are produced by `producer`. */
  def create(owner: LongPollOwner, producer: LongPollInstanceId): F[LongPollSessionId]

  /** Appends encoded events to the session and wakes up the waiting pollers. */
  def append(id: LongPollSessionId, events: Vector[String]): F[LongPollingSessionStore.AppendResult]

  /** Marks the session as ended. Events that were already appended are still delivered. Does nothing if the session has
    * already ended or does not exist.
    */
  def end(id: LongPollSessionId, reason: LongPollEndReason): F[Unit]

  /** Renews the lease of the producer. A session whose lease has expired is considered to have lost its producer.
    *
    * @return
    *   false if the session no longer exists or has ended, meaning the producer should stop.
    */
  def renewLease(id: LongPollSessionId, producer: LongPollInstanceId): F[Boolean]

  /** Drops the events up to and including `ack`, refreshes the idle timeout and returns the remaining events. */
  def read(
    id: LongPollSessionId,
    owner: LongPollOwner,
    ack: Option[LongPollCursor],
  ): F[LongPollingSessionStore.ReadResult]

  /** Acquiring the resource starts listening for changes (appends and ends) of the session. The returned effect
    * completes on the first change after the acquisition.
    *
    * Acquire this before [[read]] to not miss changes that happen between the [[read]] and the wait.
    */
  def changes(id: LongPollSessionId): Resource[F, F[Unit]]
}
object LongPollingSessionStore {

  /** @param idleTimeout
    *   the session expires if it is not polled for this long. Must be longer than the time it takes the client to make
    *   the next request after a poll returns, including retries.
    * @param leaseTimeout
    *   the producer is considered lost if it does not renew the lease for this long.
    * @param maxBufferedEvents
    *   if the client does not acknowledge the events and more than this many are buffered, the session ends with
    *   [[LongPollEndReason.Overflow]].
    */
  final case class Config(
    idleTimeout: FiniteDuration = 60.seconds,
    leaseTimeout: FiniteDuration = 10.seconds,
    maxBufferedEvents: Int = 1000,
  )

  enum AppendResult derives CanEqual {

    /** The events were appended. */
    case Appended

    /** The events were not appended because the buffer is full. The producer should end the session. */
    case Overflow

    /** The session no longer exists or has ended. The producer should stop. */
    case Gone
  }

  enum ReadResult derives CanEqual {

    /** The session does not exist or belongs to somebody else. */
    case NotFound

    /** @param events
      *   the events after `ack`, in order.
      * @param ended
      *   [[Some]] if the session has ended. If the producer's lease has expired, the store ends the session with
      *   [[LongPollEndReason.ProducerLost]].
      */
    case Found(events: Vector[(LongPollCursor, String)], ended: Option[LongPollEndReason])
  }
}
