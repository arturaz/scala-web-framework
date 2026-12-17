package framework.utils

import framework.api.FrameworkHeaders
import framework.data.{FrameworkDateTime, LongPollCursor, LongPollRequest, LongPollResponse, LongPollSessionId}
import framework.prelude.{*, given}
import org.scalajs.dom
import org.scalajs.dom.{AbortController, Event, MessageEvent, MessageEventInit, RequestCredentials, RequestInit}
import sttp.model.{QueryParams, Uri}

import scala.concurrent.Future
import scala.concurrent.duration.*
import scala.scalajs.js
import scala.scalajs.js.timers.SetTimeoutHandle
import scala.util.{Failure, Success}

/** A single long-polling session: polls the endpoint in a loop until the session ends or the requests keep failing.
  *
  * Each received event is passed to `onEvent` as a [[MessageEvent]] whose `data` is the event encoded the same way as
  * it would be sent via SSE or WebSocket, so the same decoding works for all transports.
  *
  * @param uri
  *   the URI of the long-poll endpoint, without the long-polling query parameters.
  * @param prepareUri
  *   invoked before every request, for example to refresh the client tracing parameter.
  * @param retryDelays
  *   when a request fails because of the network or a server error (5xx), it is retried with the same session after
  *   these delays. Polls are idempotent, so retrying does not lose or duplicate events. Requests without a session are
  *   not retried, as the server logic would run again.
  * @param onEvent
  *   invoked for every event.
  * @param onEnd
  *   invoked once when the session ends or the requests keep failing. Nothing is invoked after it.
  */
class LongPollConnection(
  uri: Uri,
  prepareUri: Uri => Uri,
  withCredentials: Boolean,
  retryDelays: List[FiniteDuration],
  onEvent: MessageEvent => Unit,
  onEnd: Event => Unit,
) {
  private var stopped = false
  private var session = Option.empty[LongPollSessionId]
  private var lastCursor = Option.empty[LongPollCursor]
  private var inFlight = Option.empty[AbortController]
  private var retryTimer = Option.empty[SetTimeoutHandle]

  /** Starts polling. */
  def start(): Unit = poll(retryDelays)

  /** Stops polling, aborting the request in flight. [[onEnd]] is not invoked. */
  def stop(): Unit = {
    stopped = true
    inFlight.foreach(_.abort())
    inFlight = None
    retryTimer.foreach(js.timers.clearTimeout)
    retryTimer = None
  }

  private enum PollFailure {

    /** Worth retrying with the same session. */
    case Transient(description: String)

    /** Retrying will not help. */
    case Permanent(description: String)

    def description: String
  }

  private def poll(retriesLeft: List[FiniteDuration]): Unit = if (!stopped) {
    val controller = new AbortController()
    inFlight = Some(controller)

    val requestUri = prepareUri(LongPollRequest.addTo(uri, LongPollRequest(session, lastCursor)))
    val init = new RequestInit {}
    init.credentials = if (withCredentials) RequestCredentials.include else RequestCredentials.`same-origin`
    init.signal = controller.signal
    init.cache = dom.RequestCache.`no-store`

    val response: Future[Either[PollFailure, LongPollResponse]] =
      dom
        .fetch(requestUri.toString, init)
        .toFuture
        .flatMap { response =>
          if (response.ok) response.text().toFuture.map { text =>
            decodeJson[LongPollResponse](text).left
              .map(err => PollFailure.Permanent(s"Failed to decode long-poll response: ${err.getMessage}"))
          }
          else {
            val description = s"Long-poll request failed with HTTP ${response.status}"
            Future.successful(
              Left(
                if (response.status >= 500) PollFailure.Transient(description) else PollFailure.Permanent(description)
              )
            )
          }
        }
        .recover { case err => Left(PollFailure.Transient(s"Long-poll request failed: ${err.getMessage}")) }

    response.onComplete { result =>
      if (!stopped) {
        inFlight = None
        result match {
          case Success(Right(response)) => onResponse(response)
          case Success(Left(PollFailure.Transient(description))) if session.isDefined && retriesLeft.nonEmpty =>
            val delay = retriesLeft.head
            log.warning(s"$description, retrying in $delay (uri=$uri)")
            retryTimer = Some(js.timers.setTimeout(delay)(poll(retriesLeft.tail)))
          case Success(Left(failure)) =>
            end(failure.description)
          case Failure(err) =>
            end(s"Long-poll request failed: ${err.getMessage}")
        }
      }
    }
  }

  private def onResponse(response: LongPollResponse): Unit = {
    session = Some(response.session)

    response.events.foreach { event =>
      // Skip the events that we have already seen, which can happen when a response was lost and we retried.
      if (!stopped && lastCursor.forall(last => event.cursor.unwrap > last.unwrap)) {
        lastCursor = Some(event.cursor)
        val init = new MessageEventInit {}
        init.data = event.data.noSpaces
        onEvent(new MessageEvent("message", init))
      }
    }

    response.ended match {
      case None         => poll(retryDelays)
      case Some(reason) => end(show"Long-poll session ended: $reason")
    }
  }

  private def end(description: String): Unit = if (!stopped) {
    log.debug(s"$description (uri=$uri)")
    stop()
    onEnd(new Event("error"))
  }
}
object LongPollConnection {

  /** Retries a failed request for up to ~15 seconds, well within the server's idle timeout. */
  val defaultRetryDelays: List[FiniteDuration] = List(1.second, 2.seconds, 4.seconds, 8.seconds)

  /** Sets the client tracing query parameter to the current time.
    *
    * Uses a query parameter instead of a header to keep the request simple, so that cross-origin requests do not need a
    * CORS preflight.
    */
  def withClientRequestTracing(uri: Uri, now: () => FrameworkDateTime): Uri = {
    val (name, value) = FrameworkHeaders.`X-Request-Started-At`(now())
    uri
      .withParams(QueryParams.fromMultiSeq(uri.params.toMultiSeq.filterNot { case (key, _) => key == name }))
      .addParam(name, value)
  }
}
