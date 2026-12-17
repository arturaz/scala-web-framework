package framework.longpoll

import cats.effect.kernel.Unique
import cats.effect.std.SecureRandom
import cats.effect.syntax.all.*
import cats.effect.{Async, Deferred, Ref, Resource}
import cats.syntax.all.*
import dev.profunktor.redis4cats.RedisCommands
import dev.profunktor.redis4cats.data.RedisChannel
import dev.profunktor.redis4cats.effects.ScriptOutputType
import dev.profunktor.redis4cats.pubsub.SubscribeCommands
import framework.data.{LongPollCursor, LongPollEndReason, LongPollSessionId}
import framework.longpoll.LongPollingSessionStore.{AppendResult, Config, ReadResult}
import framework.prelude.appLogger
import framework.redis.RedisKeyPrefix
import scribe.cats.*

import scala.concurrent.duration.*
import scala.util.Try

/** A [[LongPollingSessionStore]] that keeps the sessions in Redis, so that any server instance can serve the polls of
  * any session.
  *
  * Per session (the `{id}` hash tag keeps them in one Redis Cluster slot):
  *   - `<prefix>longpoll:{id}:meta` - a hash with the `owner`, the `producer` and, once ended, the `ended` reason.
  *     Expires after [[Config.idleTimeout]] without a read.
  *   - `<prefix>longpoll:{id}:events` - a list of `<cursor>|<encoded event>`, with the same expiry as `meta`.
  *   - `<prefix>longpoll:{id}:cursor` - the last used cursor, with the same expiry as `meta`.
  *   - `<prefix>longpoll:{id}:lease` - set by the producer, expires after [[Config.leaseTimeout]].
  *
  * Every change is published to `<prefix>longpoll:changes` with the session id as the message. Every instance
  * subscribes to it once and wakes up its local waiters.
  *
  * All operations are Lua scripts, so they are atomic.
  */
object RedisLongPollingSessionStore {

  def resource[F[_]: Async](
    cmd: RedisCommands[F, String, String],
    subscribe: SubscribeCommands[F, [X] =>> fs2.Stream[F, X], String, String],
    redisPrefix: RedisKeyPrefix[String],
    config: Config,
  ): Resource[F, LongPollingSessionStore[F]] =
    for {
      random <- Resource.eval(SecureRandom.javaSecuritySecureRandom[F])
      waiters <- Resource.eval(Ref.of[F, Map[LongPollSessionId, Map[Unique.Token, Deferred[F, Unit]]]](Map.empty))
      impl = new Impl(cmd, redisPrefix.prefix + "longpoll:", config, random, waiters)
      _ <- impl.listenForChanges(subscribe).compile.drain.background
    } yield impl

  private object Fields {
    val Owner = "owner"
    val Producer = "producer"
    val Ended = "ended"
  }

  private object Scripts {

    /** KEYS: meta, lease. ARGV: owner, producer, idleTimeoutMs, leaseTimeoutMs. */
    val create: String =
      s"""
         |redis.call('HSET', KEYS[1], '${Fields.Owner}', ARGV[1], '${Fields.Producer}', ARGV[2])
         |redis.call('PEXPIRE', KEYS[1], ARGV[3])
         |redis.call('SET', KEYS[2], ARGV[2], 'PX', ARGV[4])
         |return 1
         |""".stripMargin

    /** KEYS: meta, events, cursor. ARGV: channel, id, maxBufferedEvents, events...
      *
      * Returns the number of appended events, -1 if the session is gone or -2 on overflow.
      */
    val append: String =
      s"""
         |if redis.call('EXISTS', KEYS[1]) == 0 or redis.call('HEXISTS', KEYS[1], '${Fields.Ended}') == 1 then
         |  return -1
         |end
         |local count = #ARGV - 3
         |if redis.call('LLEN', KEYS[2]) + count > tonumber(ARGV[3]) then return -2 end
         |for i = 4, #ARGV do
         |  local cursor = redis.call('INCR', KEYS[3])
         |  redis.call('RPUSH', KEYS[2], cursor .. '|' .. ARGV[i])
         |end
         |local ttl = redis.call('PTTL', KEYS[1])
         |if ttl > 0 then
         |  redis.call('PEXPIRE', KEYS[2], ttl)
         |  redis.call('PEXPIRE', KEYS[3], ttl)
         |end
         |redis.call('PUBLISH', ARGV[1], ARGV[2])
         |return count
         |""".stripMargin

    /** KEYS: meta. ARGV: reason, channel, id. */
    val end: String =
      s"""
         |if redis.call('EXISTS', KEYS[1]) == 0 or redis.call('HEXISTS', KEYS[1], '${Fields.Ended}') == 1 then
         |  return 0
         |end
         |redis.call('HSET', KEYS[1], '${Fields.Ended}', ARGV[1])
         |redis.call('PUBLISH', ARGV[2], ARGV[3])
         |return 1
         |""".stripMargin

    /** KEYS: meta, lease. ARGV: producer, leaseTimeoutMs. Returns 1 if renewed. */
    val renewLease: String =
      s"""
         |if redis.call('EXISTS', KEYS[1]) == 0 or redis.call('HEXISTS', KEYS[1], '${Fields.Ended}') == 1 then
         |  return 0
         |end
         |if redis.call('HGET', KEYS[1], '${Fields.Producer}') ~= ARGV[1] then return 0 end
         |redis.call('SET', KEYS[2], ARGV[1], 'PX', ARGV[2])
         |return 1
         |""".stripMargin

    /** KEYS: meta, events, cursor, lease. ARGV: owner, ack (empty if none), idleTimeoutMs.
      *
      * Returns `{'notfound'}` or `{'ok', <ended reason or empty>, <events>...}`.
      */
    val read: String =
      s"""
         |if redis.call('EXISTS', KEYS[1]) == 0 or redis.call('HGET', KEYS[1], '${Fields.Owner}') ~= ARGV[1] then
         |  return {'notfound'}
         |end
         |redis.call('PEXPIRE', KEYS[1], ARGV[3])
         |redis.call('PEXPIRE', KEYS[2], ARGV[3])
         |redis.call('PEXPIRE', KEYS[3], ARGV[3])
         |local ack = tonumber(ARGV[2])
         |if ack then
         |  while true do
         |    local head = redis.call('LINDEX', KEYS[2], 0)
         |    if not head then break end
         |    local separator = string.find(head, '|', 1, true)
         |    if tonumber(string.sub(head, 1, separator - 1)) <= ack then
         |      redis.call('LPOP', KEYS[2])
         |    else
         |      break
         |    end
         |  end
         |end
         |local ended = redis.call('HGET', KEYS[1], '${Fields.Ended}')
         |if not ended and redis.call('EXISTS', KEYS[4]) == 0 then
         |  ended = '${LongPollEndReason.ProducerLost}'
         |  redis.call('HSET', KEYS[1], '${Fields.Ended}', ended)
         |end
         |local result = {'ok', ended or ''}
         |local events = redis.call('LRANGE', KEYS[2], 0, -1)
         |for i = 1, #events do result[#result + 1] = events[i] end
         |return result
         |""".stripMargin
  }

  private class Impl[F[_]: Async](
    cmd: RedisCommands[F, String, String],
    prefix: String,
    config: Config,
    random: SecureRandom[F],
    waiters: Ref[F, Map[LongPollSessionId, Map[Unique.Token, Deferred[F, Unit]]]],
  ) extends LongPollingSessionStore[F] {
    // Must be a `def` to get the latest applied logger each time.
    private def log = appLogger.f[F]

    private val changesChannel = prefix + "changes"

    private def key(id: LongPollSessionId, suffix: String) = s"$prefix{${id.unwrap}}:$suffix"
    private def metaKey(id: LongPollSessionId) = key(id, "meta")
    private def eventsKey(id: LongPollSessionId) = key(id, "events")
    private def cursorKey(id: LongPollSessionId) = key(id, "cursor")
    private def leaseKey(id: LongPollSessionId) = key(id, "lease")

    private val idleTimeoutMs = config.idleTimeout.toMillis.toString
    private val leaseTimeoutMs = config.leaseTimeout.toMillis.toString

    private def evalLong(script: String, keys: List[String], args: List[String]): F[Long] =
      cmd.eval(script, ScriptOutputType.Integer[String], keys, args)

    /** Wakes up the local waiters of the sessions whose ids are published, restarting on errors. */
    def listenForChanges(
      subscribe: SubscribeCommands[F, [X] =>> fs2.Stream[F, X], String, String]
    ): fs2.Stream[F, Unit] =
      subscribe
        .subscribe(RedisChannel(changesChannel))
        .evalMap(id => wakeUp(LongPollSessionId(id)))
        .handleErrorWith { err =>
          fs2.Stream.exec(log.error(s"Long-polling change listener failed, restarting", err)) ++
            fs2.Stream.sleep_[F](1.second) ++
            listenForChanges(subscribe)
        }

    private def wakeUp(id: LongPollSessionId): F[Unit] =
      waiters
        .modify(map => (map - id, map.get(id)))
        .flatMap(_.fold(Async[F].unit)(_.values.toVector.traverse_(_.complete(()).void)))

    override def create(owner: LongPollOwner, producer: LongPollInstanceId): F[LongPollSessionId] =
      for {
        id <- LongPollIds.newSessionId(random)
        _ <- evalLong(
          Scripts.create,
          List(metaKey(id), leaseKey(id)),
          List(owner.hash, producer.value, idleTimeoutMs, leaseTimeoutMs),
        )
      } yield id

    override def append(id: LongPollSessionId, events: Vector[String]): F[AppendResult] =
      evalLong(
        Scripts.append,
        List(metaKey(id), eventsKey(id), cursorKey(id)),
        List(changesChannel, id.unwrap, config.maxBufferedEvents.toString) ++ events,
      ).map {
        case -1 => AppendResult.Gone
        case -2 => AppendResult.Overflow
        case _  => AppendResult.Appended
      }

    override def end(id: LongPollSessionId, reason: LongPollEndReason): F[Unit] =
      evalLong(Scripts.end, List(metaKey(id)), List(reason.toString, changesChannel, id.unwrap)).void

    override def renewLease(id: LongPollSessionId, producer: LongPollInstanceId): F[Boolean] =
      evalLong(Scripts.renewLease, List(metaKey(id), leaseKey(id)), List(producer.value, leaseTimeoutMs)).map(_ == 1L)

    override def read(id: LongPollSessionId, owner: LongPollOwner, ack: Option[LongPollCursor]): F[ReadResult] =
      cmd
        .eval(
          Scripts.read,
          ScriptOutputType.Multi[String],
          List(metaKey(id), eventsKey(id), cursorKey(id), leaseKey(id)),
          List(owner.hash, ack.fold("")(_.unwrap.toString), idleTimeoutMs),
        )
        .flatMap {
          case "ok" :: ended :: events =>
            Async[F].fromEither(
              for {
                ended <- Option.when(ended.nonEmpty)(ended).traverse(parseEndReason)
                events <- events.toVector.traverse(parseEvent)
              } yield ReadResult.Found(events, ended)
            )
          case _ =>
            Async[F].pure(ReadResult.NotFound)
        }

    private def parseEndReason(str: String): Either[Throwable, LongPollEndReason] =
      Try(LongPollEndReason.valueOf(str)).toEither

    private def parseEvent(str: String): Either[Throwable, (LongPollCursor, String)] = {
      val separator = str.indexOf('|')
      str
        .substring(0, separator.max(0))
        .toLongOption
        .map(cursor => (LongPollCursor(cursor), str.substring(separator + 1)))
        .toRight(new IllegalStateException(s"Invalid long-polling event in Redis: $str"))
    }

    override def changes(id: LongPollSessionId): Resource[F, F[Unit]] =
      Resource
        .make(
          for {
            token <- Unique[F].unique
            deferred <- Deferred[F, Unit]
            _ <- waiters.update(map => map.updated(id, map.getOrElse(id, Map.empty).updated(token, deferred)))
          } yield (token, deferred)
        ) { case (token, _) =>
          waiters.update { map =>
            map.get(id).map(_ - token) match {
              case None                                 => map
              case Some(remaining) if remaining.isEmpty => map - id
              case Some(remaining)                      => map.updated(id, remaining)
            }
          }
        }
        .map { case (_, deferred) => deferred.get }
  }
}
