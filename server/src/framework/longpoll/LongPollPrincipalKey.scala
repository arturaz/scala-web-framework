package framework.longpoll

/** Turns the principal (the result of the endpoint's security logic) into a key that is stable across requests and
  * server instances, e.g. the user id.
  *
  * Long-polling sessions are bound to this key, so only the principal that started a session can poll it. Do not
  * include data that changes when the credentials are refreshed (like token expiry), otherwise sessions end on every
  * refresh.
  */
trait LongPollPrincipalKey[-Principal] {
  def key(principal: Principal): String
}
object LongPollPrincipalKey {
  def apply[Principal](f: Principal => String): LongPollPrincipalKey[Principal] = f(_)

  /** For endpoints without authentication. */
  given unit: LongPollPrincipalKey[Unit] = _ => ""
}
