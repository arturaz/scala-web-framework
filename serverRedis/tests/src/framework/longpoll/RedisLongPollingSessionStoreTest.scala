package framework.longpoll

import cats.effect.{IO, Resource}
import dev.profunktor.redis4cats.otel4s.TracedRedisConfig
import dev.profunktor.redis4cats.syntax.literals.*
import framework.redis.RedisKeyPrefix
import framework.utils.{RedisInit, WithRedis}
import org.typelevel.otel4s.trace.TracerProvider

/** Needs a Redis server at `localhost:6379`, for example from `./dockerCompose`. */
class RedisLongPollingSessionStoreTest
    extends LongPollingSessionStoreSuite
    with WithRedis[String, String](
      {
        import RedisInit.defaultLogger
        RedisInit.redisResourceStringCodec(
          redis"redis://localhost",
          TracedRedisConfig[IO, String, String](
            spanName = cmd => s"redis: $cmd",
            configureSpanBuilder = (builder, _) => builder,
            recordKey = None,
            recordValue = None,
          ),
        )(using tracerProvider = TracerProvider.noop)
      },
      RedisKeyPrefix("framework-tests:"),
    ) {

  override def makeStore(config: LongPollingSessionStore.Config): Resource[IO, LongPollingSessionStore[IO]] =
    for {
      redis <- redisResourceCached
      cmd <- redis.mkCommands
      pubSub <- redis.mkPubSub
      store <- RedisLongPollingSessionStore.resource[IO](cmd, pubSub, redisPrefix, config)
    } yield store
}
