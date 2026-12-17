package framework.exts

import com.raquo.airstream.custom.CustomSource
import framework.sourcecode.DefinedAt
import framework.utils.LongPollConnection
import org.scalajs.dom.{ErrorEvent, EventSource, MessageEvent}

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.FiniteDuration
import scala.scalajs.js.JSON
import org.scalajs.dom.Event
import org.scalajs.dom.WebSocket

trait EventStreamBooleanExts {
  extension (stream: EventStream[Boolean]) {
    def collectTrues: EventStream[Unit] = stream.collect { case true => () }

    def collectFalses: EventStream[Unit] = stream.collect { case false => () }
  }
}

given frameworkEventStreamBooleanExts: EventStreamBooleanExts = new EventStreamBooleanExts {}

trait EventStreamExts {
  extension [A](stream: EventStream[A]) {

    /** Combines `mapTo` and `toSignal`. */
    def mapToSignal[B](compute: => B): Signal[B] =
      stream.mapTo(compute).toSignal(compute)

    /** Combines `map` and `toSignal`. `compute` is called with [[None]] initially and then with the `Some(value)` from
      * the [[EventStream]].
      */
    def mapToSignal[B](compute: Option[A] => B): Signal[B] =
      stream.map(a => compute(Some(a))).toSignal(compute(None))

    /** Gives a window of the previous and the current value of the [[EventStream]]. */
    def changedValues: EventStream[(Option[A], A)] = {
      var last = Option.empty[A]
      stream.map { a =>
        val result = (last, a)
        last = Some(a)
        result
      }
    }
  }
}
given frameworkEventStreamExts: EventStreamExts = new EventStreamExts {}

enum EventStreamInstruction[+A] {

  /** Emit a given value. */
  case Emit(value: A)

  /** Emit a sequence of values. */
  case EmitSeq(values: Seq[A])

  /** Wait for a given duration. */
  case Delay(time: FiniteDuration)
}
object EventStreamInstruction {

  /** Schedules a delay of 0ms. */
  def Yield: EventStreamInstruction[Nothing] = Delay(FiniteDuration(0, TimeUnit.MILLISECONDS))
}

extension (obj: EventStream.type) {

  /** As [[EventStream.fromCustomSource]] but stores the subscription for you. */
  def fromCustomSourceWithSubscription[A, TSubscription](
    shouldStart: CustomSource.StartIndex => Boolean = _ => true,
    start: (
      CustomSource.FireValue[A],
      CustomSource.FireError,
      CustomSource.GetStartIndex,
      CustomSource.GetIsStarted,
    ) => TSubscription,
    stop: (CustomSource.StartIndex, TSubscription) => Unit,
  )(using DefinedAt): EventStream[A] = {
    var maybeSubscription = Option.empty[TSubscription]
    EventStream.fromCustomSource(
      shouldStart,
      start = (fireValue, fireError, getStartIndex, getIsStarted) => {
        val subscription = start(fireValue, fireError, getStartIndex, getIsStarted)
        maybeSubscription = Some(subscription)
      },
      stop = startIndex => {
        maybeSubscription match {
          case None =>
            log.warning("No subscription to stop")
          case Some(subscription) =>
            stop(startIndex, subscription)
            maybeSubscription = None
        }
      },
    )
  }

  /** Creates an [[EventStream]] from a DOM event source. */
  def fromDomEventSource(
    create: => EventSource,
    convertError: Event => Throwable = { evt =>
      new Exception(s"An error occurred while getting events from EventSource: ${JSON.stringify(evt, space = 2)}")
    },
  ): EventStream[MessageEvent] = {
    fromCustomSourceWithSubscription(
      start = (fireValue: CustomSource.FireValue[MessageEvent], fireError, getStartIndex, getIsStarted) => {
        val evtSource = create
        evtSource.onmessage = evt => fireValue(evt)
        evtSource.onerror = evt => {
          fireError(convertError(evt))
          // Make sure to manually close the event source to prevent reconnection.
          evtSource.close()
        }
        evtSource
      },
      stop = (_, evtSource) => {
        evtSource.close()
      },
    )
  }

  /** Creates an [[EventStream]] from a DOM event source which emits `Right([[MessageEvent]])` and then finally
    * `Left([[Event]])`, after which the event source is closed.
    */
  def fromDomEventSourceEither(
    create: => EventSource
  ): EventStream[Either[Event, MessageEvent]] = {
    fromCustomSourceWithSubscription(
      start = (
        fireValue: CustomSource.FireValue[Either[Event, MessageEvent]],
        fireError,
        getStartIndex,
        getIsStarted,
      ) => {
        val evtSource = create
        evtSource.onmessage = evt => fireValue(Right(evt))
        evtSource.onerror = evt => {
          fireValue(Left(evt))
          // Make sure to manually close the event source to prevent reconnection.
          evtSource.close()
        }
        evtSource
      },
      stop = (_, evtSource) => {
        evtSource.close()
      },
    )
  }

  /** Creates an [[EventStream]] from a [[WebSocket]]. */
  def fromWebSocket(
    create: => WebSocket,
    convertError: Event => Throwable = { evt =>
      new Exception(s"An error occurred while getting events from WebSocket: ${JSON.stringify(evt, space = 2)}")
    },
  ): EventStream[MessageEvent] = {
    fromCustomSourceWithSubscription(
      start = (fireValue: CustomSource.FireValue[MessageEvent], fireError, getStartIndex, getIsStarted) => {
        val evtSource = create
        evtSource.onmessage = evt => fireValue(evt)
        evtSource.onerror = evt => {
          fireError(convertError(evt))
          // Make sure to manually close the event source to prevent reconnection.
          evtSource.close()
        }
        evtSource
      },
      stop = (_, evtSource) => {
        evtSource.close()
      },
    )
  }

  /** Creates an [[EventStream]] from a [[WebSocket]] which emits `Right([[MessageEvent]])` and then finally
    * `Left([[Event]])`, after which the [[WebSocket]] is closed.
    */
  def fromWebSocketEither(
    create: => WebSocket
  ): EventStream[Either[Event, MessageEvent]] = {
    fromCustomSourceWithSubscription(
      start = (
        fireValue: CustomSource.FireValue[Either[Event, MessageEvent]],
        fireError,
        getStartIndex,
        getIsStarted,
      ) => {
        val webSocket = create
        webSocket.onmessage = evt => fireValue(Right(evt))
        webSocket.onerror = evt => {
          fireValue(Left(evt))
          // Make sure to manually close the web socket to prevent reconnection.
          webSocket.close()
        }
        webSocket
      },
      stop = (_, evtSource) => {
        evtSource.close()
      },
    )
  }

  /** Creates an [[EventStream]] from a long-polling session which emits `Right([[MessageEvent]])` and then finally
    * `Left([[Event]])` when the session ends or the requests keep failing, after which polling stops.
    *
    * @see
    *   [[LongPollConnection]]
    */
  def fromLongPollEither(
    create: (MessageEvent => Unit, Event => Unit) => LongPollConnection
  ): EventStream[Either[Event, MessageEvent]] = {
    fromCustomSourceWithSubscription(
      start = (
        fireValue: CustomSource.FireValue[Either[Event, MessageEvent]],
        fireError,
        getStartIndex,
        getIsStarted,
      ) => {
        val connection = create(evt => fireValue(Right(evt)), evt => fireValue(Left(evt)))
        connection.start()
        connection
      },
      stop = (_, connection) => {
        connection.stop()
      },
    )
  }

  /** As [[fromLongPollEither]] but emits an error when the session ends. */
  def fromLongPoll(
    create: (MessageEvent => Unit, Event => Unit) => LongPollConnection,
    convertError: Event => Throwable = { evt =>
      new Exception(s"An error occurred while getting events via long polling: ${JSON.stringify(evt, space = 2)}")
    },
  ): EventStream[MessageEvent] = {
    fromCustomSourceWithSubscription(
      start = (fireValue: CustomSource.FireValue[MessageEvent], fireError, getStartIndex, getIsStarted) => {
        val connection = create(fireValue(_), evt => fireError(convertError(evt)))
        connection.start()
        connection
      },
      stop = (_, connection) => {
        connection.stop()
      },
    )
  }

  /** Create an [[EventStream]] from a sequence of [[EventStreamEvent]].
    *
    * Example:
    * {{{
    * EventStream.fromInstructions(Delay(5.seconds), Emit("foo"), Delay(10.seconds), Emit("bar"))
    * }}}
    *
    * @param emitOnce
    *   see [[EventStream.fromValue]]
    */
  def fromInstructions[A](
    emitOnce: Boolean = false,
    instructions: EventStreamInstruction[A]*
  ): EventStream[A] =
    fromInstructionsSeq(_ => instructions, emitOnce)

  /** @see [[fromInstructions]] */
  def fromInstructionsSeq[A](
    createInstructions: EventStreamInstruction.type => Seq[EventStreamInstruction[A]],
    emitOnce: Boolean = false,
  ): EventStream[A] = {
    val instructions = createInstructions(EventStreamInstruction)
    var currentDelay = FiniteDuration(0, TimeUnit.MILLISECONDS)

    val streams = instructions.flatMap {
      case EventStreamInstruction.Delay(time) =>
        currentDelay += time
        None

      case EventStreamInstruction.Emit(value) =>
        val stream =
          if (currentDelay.length == 0) EventStream.fromValue(value, emitOnce)
          else EventStream.delay(currentDelay.toMillis.toInt, value, emitOnce)

        Some(stream)

      case EventStreamInstruction.EmitSeq(values) =>
        val stream =
          if (currentDelay.length == 0) EventStream.fromSeq(values, emitOnce)
          else
            EventStream
              .delay(currentDelay.toMillis.toInt, (), emitOnce)
              .flatMapSwitch(_ => EventStream.fromSeq(values, emitOnce))

        Some(stream)
    }

    EventStream.mergeSeq(streams)
  }
}
