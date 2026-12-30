package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.FetchJson
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import io.circe.Json
import org.scalajs.dom.window
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.concurrent.duration.{DurationInt, FiniteDuration}

private[map] object MapFile {
  /** How long after failing to load a file isn't asked for again. Otherwise, moving through a plan's
    * steps while the site can't be reached would ask for it at every step. */
  val retryDelay: FiniteDuration = 10.seconds

  enum State[+T] {
    /** @param failed whether it was asked for before and couldn't be had */
    case Missing(failed: Boolean, loading: Boolean)
    case Loaded(value: T)

    def toOption: Option[T] =
      this match {
        case Loaded(value) => Some(value)
        case Missing(_, _) => None
      }

    /** Whether it couldn't be had the last time it was asked for. Stays true while it's asked for
      * again, so that what's shown doesn't flicker. */
    def hasFailed: Boolean =
      this match {
        case Missing(failed, _) => failed
        case Loaded(_) => false
      }

    def isLoading: Boolean =
      this match {
        case Missing(_, loading) => loading
        case Loaded(_) => false
      }
  }

  /** @param read gives nothing if the file isn't what it should be, which counts as not having it */
  def from[T](url: => String)(read: Json => Option[T]): MapFile[T] =
    MapFile(() => FetchJson(url).map(_.flatMap(read)), () => window.performance.now())
}

/** A file the map uses, kept once it has loaded. One that can't be had is asked for again the next
  * time something needs it, rather than on a timer. It's never asked for while it's still being
  * fetched, nor for [[MapFile.retryDelay]] after failing, unless forced.
  *
  * @param fetch gives nothing if the file can't be had
  * @param now   the time in milliseconds, from any fixed point
  */
private[map] final class MapFile[T](fetch: () => Future[Option[T]], now: () => Double) {
  import MapFile.State

  private val stateVar = Var[State[T]](State.Missing(failed = false, loading = false))
  private var loading = Option.empty[Future[Option[T]]]
  private var failedAt = Option.empty[Double]

  val state: Signal[State[T]] = stateVar.signal

  /** The file, if it has loaded */
  def loaded: Option[T] =
    stateVar.now().toOption

  def hasFailed: Boolean =
    stateVar.now().hasFailed

  /** Gives the file, asking for it if it hasn't loaded, or nothing if it can't be had
    *
    * @param force asks even if it has only just failed to load, for when the user says to try again
    */
  def load(force: Boolean = false): Future[Option[T]] =
    loaded match {
      case Some(value) => Future.successful(Some(value))
      case None if !force && loading.isEmpty && isWaiting => Future.successful(None)
      case None => loading.getOrElse {
        val previouslyFailed = hasFailed
        stateVar.set(State.Missing(previouslyFailed, loading = true))
        val result = fetch().recover(_ => None).map { result =>
          loading = None
          failedAt = Option.when(result.isEmpty)(now())
          stateVar.set(result.fold(State.Missing(failed = true, loading = false))(State.Loaded(_)))
          result
        }
        loading = Some(result)
        result
      }
    }

  /** Asks for the file if nothing has yet */
  def loadOnce(): Unit =
    if (stateVar.now() == State.Missing(failed = false, loading = false)) load(): Unit

  private def isWaiting: Boolean =
    failedAt.exists(now() - _ < MapFile.retryDelay.toMillis)
}
