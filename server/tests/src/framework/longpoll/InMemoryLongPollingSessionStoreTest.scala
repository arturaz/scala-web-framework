package framework.longpoll

import cats.effect.{IO, Resource}

class InMemoryLongPollingSessionStoreTest extends LongPollingSessionStoreSuite {
  override def makeStore(config: LongPollingSessionStore.Config): Resource[IO, LongPollingSessionStore[IO]] =
    Resource.eval(InMemoryLongPollingSessionStore[IO](config))

  test("owner: ignores query parameter order and depends on the principal, path and parameters") {
    val a = LongPolling.owner("user", "/api/x", Seq("a" -> "1", "b" -> "2"))
    assertEquals(a, LongPolling.owner("user", "/api/x", Seq("b" -> "2", "a" -> "1")))
    assertNotEquals(a, LongPolling.owner("other", "/api/x", Seq("a" -> "1", "b" -> "2")))
    assertNotEquals(a, LongPolling.owner("user", "/api/y", Seq("a" -> "1", "b" -> "2")))
    assertNotEquals(a, LongPolling.owner("user", "/api/x", Seq("a" -> "1", "b" -> "3")))
  }
}
