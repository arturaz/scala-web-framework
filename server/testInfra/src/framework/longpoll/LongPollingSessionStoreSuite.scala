package framework.longpoll

import cats.effect.{Deferred, IO, Resource}
import framework.data.{LongPollCursor, LongPollEndReason, LongPollRequest, LongPollResponse, LongPollSessionId}
import framework.longpoll.LongPollingSessionStore.{AppendResult, ReadResult}
import framework.utils.FrameworkTestSuite
import io.circe.Json

import scala.concurrent.duration.*

/** Tests for a [[LongPollingSessionStore]] implementation and for [[LongPolling]] on top of it.
  *
  * Every implementation must pass these, so that [[LongPolling]] behaves the same regardless of the store.
  */
trait LongPollingSessionStoreSuite extends FrameworkTestSuite {

  /** Creates an empty store. */
  def makeStore(config: LongPollingSessionStore.Config): Resource[IO, LongPollingSessionStore[IO]]

  private val owner = LongPollOwner("owner")
  private val otherOwner = LongPollOwner("other")
  private val producer = LongPollInstanceId("producer")

  /** Generous timeouts, so that a busy machine (e.g. tests running alongside a compile) does not expire a session or a
    * lease that a test expects to stay alive. Tests that expect expiry shorten them.
    */
  val storeConfig: LongPollingSessionStore.Config = LongPollingSessionStore.Config(
    idleTimeout = 5.seconds,
    leaseTimeout = 5.seconds,
    maxBufferedEvents = 3,
  )

  /** For tests that wait for a lease to expire. */
  val shortLeaseStoreConfig: LongPollingSessionStore.Config = storeConfig.copy(leaseTimeout = 300.millis)

  val longPollingConfig: LongPolling.Config = LongPolling.Config(
    holdFor = 300.millis,
    batchWindow = 20.millis,
    renewLeaseEvery = 50.millis,
  )

  private def withStore[A](config: LongPollingSessionStore.Config = storeConfig)(
    f: LongPollingSessionStore[IO] => IO[A]
  ): IO[A] = makeStore(config).use(f)

  private def eventsOf(result: ReadResult): Vector[(Long, String)] = result match {
    case ReadResult.NotFound         => fail("Expected the session to be found")
    case ReadResult.Found(events, _) => events.map { case (cursor, data) => (cursor.unwrap, data) }
  }

  private def endedOf(result: ReadResult): Option[LongPollEndReason] = result match {
    case ReadResult.NotFound        => fail("Expected the session to be found")
    case ReadResult.Found(_, ended) => ended
  }

  test("store: appended events get increasing cursors and are dropped once acknowledged") {
    withStore() { store =>
      for {
        id <- store.create(owner, producer)
        _ <- store.append(id, Vector("a", "b")).assertEquals(AppendResult.Appended)
        _ <- store.append(id, Vector("c|with separator")).assertEquals(AppendResult.Appended)
        expected = Vector(1L -> "a", 2L -> "b", 3L -> "c|with separator")
        _ <- store.read(id, owner, ack = None).map(eventsOf).assertEquals(expected)
        // Reading again without acknowledging returns the same events, so a retried poll loses nothing.
        _ <- store.read(id, owner, ack = None).map(eventsOf).assertEquals(expected)
        _ <- store
          .read(id, owner, ack = Some(LongPollCursor(2)))
          .map(eventsOf)
          .assertEquals(Vector(3L -> "c|with separator"))
        _ <- store.read(id, owner, ack = Some(LongPollCursor(3))).map(eventsOf).assertEquals(Vector.empty)
      } yield ()
    }
  }

  test("store: unknown sessions and other owners are not found") {
    withStore() { store =>
      for {
        id <- store.create(owner, producer)
        _ <- store.read(id, otherOwner, ack = None).assertEquals(ReadResult.NotFound)
        _ <- store.read(LongPollSessionId("unknown"), owner, ack = None).assertEquals(ReadResult.NotFound)
      } yield ()
    }
  }

  test("store: overflow when too many events are buffered") {
    withStore() { store =>
      for {
        id <- store.create(owner, producer)
        _ <- store.append(id, Vector("a", "b", "c")).assertEquals(AppendResult.Appended)
        _ <- store.append(id, Vector("d")).assertEquals(AppendResult.Overflow)
        // Acknowledging frees up space.
        _ <- store.read(id, owner, ack = Some(LongPollCursor(1)))
        _ <- store.append(id, Vector("d")).assertEquals(AppendResult.Appended)
      } yield ()
    }
  }

  test("store: ended sessions still deliver their events and accept no more") {
    withStore() { store =>
      for {
        id <- store.create(owner, producer)
        _ <- store.append(id, Vector("a"))
        _ <- store.end(id, LongPollEndReason.Completed)
        // Ending again does not change the reason.
        _ <- store.end(id, LongPollEndReason.Failed)
        _ <- store.append(id, Vector("b")).assertEquals(AppendResult.Gone)
        _ <- store.renewLease(id, producer).assertEquals(false)
        result <- store.read(id, owner, ack = None)
        _ = assertEquals(eventsOf(result), Vector(1L -> "a"))
        _ = assertEquals(endedOf(result), Some(LongPollEndReason.Completed))
      } yield ()
    }
  }

  test("store: the session ends with ProducerLost when the lease expires") {
    withStore(shortLeaseStoreConfig) { store =>
      for {
        id <- store.create(owner, producer)
        _ <- store.renewLease(id, producer).assertEquals(true)
        _ <- store.renewLease(id, LongPollInstanceId("somebody else")).assertEquals(false)
        _ <- IO.sleep(shortLeaseStoreConfig.leaseTimeout + 100.millis)
        _ <- store.read(id, owner, ack = None).map(endedOf).assertEquals(Some(LongPollEndReason.ProducerLost))
      } yield ()
    }
  }

  test("store: the session expires when it is not read") {
    withStore(storeConfig.copy(idleTimeout = 200.millis)) { store =>
      for {
        id <- store.create(owner, producer)
        _ <- IO.sleep(300.millis)
        _ <- store.renewLease(id, producer).assertEquals(false)
        _ <- store.append(id, Vector("a")).assertEquals(AppendResult.Gone)
        _ <- store.read(id, owner, ack = None).assertEquals(ReadResult.NotFound)
      } yield ()
    }
  }

  test("store: changes completes on append and on end") {
    withStore() { store =>
      for {
        id <- store.create(owner, producer)
        _ <- store.changes(id).use(changed => store.append(id, Vector("a")) >> changed.timeout(1.second))
        _ <- store.changes(id).use(changed => store.end(id, LongPollEndReason.Completed) >> changed.timeout(1.second))
      } yield ()
    }
  }

  private def longPolling(store: LongPollingSessionStore[IO]): Resource[IO, LongPolling[IO]] =
    LongPolling.resource(store, longPollingConfig)

  private def start(stream: fs2.Stream[IO, String]): IO[Either[String, fs2.Stream[IO, String]]] =
    IO.pure(Right(stream))

  private val mustNotStart: IO[Either[String, fs2.Stream[IO, String]]] =
    IO.raiseError(new Exception("start must not be invoked for an existing session"))

  extension [A](io: IO[Either[String, A]]) {
    private def orFail: IO[A] = io.flatMap {
      case Left(err)    => IO.raiseError(new Exception(err))
      case Right(value) => IO.pure(value)
    }
  }

  /** Polls like the client does until the session ends, returning all event data and the end reason. */
  private def pollUntilEnded(
    lp: LongPolling[IO],
    first: LongPollResponse,
    maxPolls: Int = 20,
  ): IO[(Vector[Json], LongPollEndReason)] = {
    def loop(response: LongPollResponse, acc: Vector[Json], pollsLeft: Int): IO[(Vector[Json], LongPollEndReason)] = {
      val all = acc ++ response.events.map(_.data)
      response.ended match {
        case Some(reason)           => IO.pure((all, reason))
        case None if pollsLeft <= 0 => IO.raiseError(new Exception("The session did not end"))
        case None =>
          val request = LongPollRequest(Some(response.session), response.events.lastOption.map(_.cursor))
          lp.handle(owner, request)(mustNotStart).orFail.flatMap(loop(_, all, pollsLeft - 1))
      }
    }

    loop(first, Vector.empty, maxPolls)
  }

  test("long polling: delivers all events of a finite stream, then Completed") {
    withStore() { store =>
      longPolling(store).use { lp =>
        val stream = fs2.Stream("1", "2") ++ fs2.Stream.sleep_[IO](100.millis) ++ fs2.Stream("3")
        lp.handle(owner, LongPollRequest(None, None))(start(stream)).orFail.flatMap(pollUntilEnded(lp, _))
      }
    }.assertEquals((Vector(Json.fromInt(1), Json.fromInt(2), Json.fromInt(3)), LongPollEndReason.Completed))
  }

  test("long polling: responds without events after holding the request") {
    withStore() { store =>
      longPolling(store).use { lp =>
        lp.handle(owner, LongPollRequest(None, None))(start(fs2.Stream.never[IO])).orFail
      }
    }.map(response => (response.events, response.ended)).assertEquals((Vector.empty, None))
  }

  test("long polling: does not start the stream when the server logic fails") {
    withStore() { store =>
      longPolling(store).use { lp =>
        lp.handle(owner, LongPollRequest(None, None))(IO.pure(Left("denied")))
      }
    }.map(_.map(_ => ())).assertEquals(Left("denied"))
  }

  test("long polling: another owner cannot poll the session") {
    withStore() { store =>
      longPolling(store).use { lp =>
        for {
          first <- lp.handle(owner, LongPollRequest(None, None))(start(fs2.Stream.never[IO])).orFail
          other <- lp.handle(otherOwner, LongPollRequest(Some(first.session), None))(mustNotStart).orFail
        } yield other.ended
      }
    }.assertEquals(Some(LongPollEndReason.NotFound))
  }

  test("long polling: the stream fails, then Failed") {
    withStore() { store =>
      longPolling(store).use { lp =>
        val stream = fs2.Stream("1") ++ fs2.Stream.raiseError[IO](new Exception("expected failure in a test"))
        lp.handle(owner, LongPollRequest(None, None))(start(stream)).orFail.flatMap(pollUntilEnded(lp, _))
      }
    }.assertEquals((Vector(Json.fromInt(1)), LongPollEndReason.Failed))
  }

  test("long polling: the producer stops when the client stops polling") {
    withStore(storeConfig.copy(idleTimeout = 200.millis)) { store =>
      for {
        finalized <- Deferred[IO, Unit]
        _ <- longPolling(store).use { lp =>
          val stream = fs2.Stream.never[IO].onFinalize(finalized.complete(()).void)
          lp.handle(owner, LongPollRequest(None, None))(start(stream)).orFail >>
            // No more polls, so the session expires and the producer notices it when renewing the lease.
            finalized.get.timeout(2.seconds)
        }
      } yield ()
    }
  }

  test("long polling: shutting down ends the sessions with ProducerLost") {
    withStore() { store =>
      for {
        first <- longPolling(store).use { lp =>
          lp.handle(owner, LongPollRequest(None, None))(start(fs2.Stream.never[IO])).orFail
        }
        // Another instance serves the next poll.
        next <- longPolling(store).use { lp =>
          lp.handle(owner, LongPollRequest(Some(first.session), None))(mustNotStart).orFail
        }
      } yield next.ended
    }.assertEquals(Some(LongPollEndReason.ProducerLost))
  }

  test("long polling: a dead producer is detected through its lease") {
    withStore(shortLeaseStoreConfig) { store =>
      for {
        // Nobody renews the lease of `producer`.
        id <- store.create(owner, producer)
        response <- longPolling(store).use { lp =>
          IO.sleep(shortLeaseStoreConfig.leaseTimeout + 100.millis) >>
            lp.handle(owner, LongPollRequest(Some(id), None))(mustNotStart).orFail
        }
      } yield response.ended
    }.assertEquals(Some(LongPollEndReason.ProducerLost))
  }

  test("long polling: another instance wakes up when the producer appends") {
    withStore() { store =>
      (longPolling(store), longPolling(store)).tupled.use { case (producing, polling) =>
        for {
          release <- Deferred[IO, Unit]
          stream = fs2.Stream.eval(release.get).as("1") ++ fs2.Stream.never[IO]
          first <- producing.handle(owner, LongPollRequest(None, None))(start(stream)).orFail
          _ = assertEquals(first.events, Vector.empty)
          second <- (
            polling.handle(owner, LongPollRequest(Some(first.session), None))(mustNotStart).orFail,
            IO.sleep(50.millis) >> release.complete(()),
          ).parTupled.map(_._1)
        } yield second.events.map(_.data)
      }
    }.assertEquals(Vector(Json.fromInt(1)))
  }
}
