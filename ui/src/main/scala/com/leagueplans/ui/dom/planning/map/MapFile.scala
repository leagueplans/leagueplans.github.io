package com.leagueplans.ui.dom.planning.map

import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import io.circe.Json
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

private[map] object MapFile {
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
    MapFile(() => FetchJson(url).map(_.flatMap(read)))
}

/** A file the map uses, kept once it has loaded. One that can't be had is asked for again the next
  * time something needs it, rather than on a timer, and never while it's still being fetched.
  *
  * @param fetch gives nothing if the file can't be had
  */
private[map] final class MapFile[T](fetch: () => Future[Option[T]]) {
  import MapFile.State

  private val stateVar = Var[State[T]](State.Missing(failed = false, loading = false))
  private var loading = Option.empty[Future[Option[T]]]

  val state: Signal[State[T]] = stateVar.signal

  /** The file, if it has loaded */
  def loaded: Option[T] =
    stateVar.now().toOption

  def hasFailed: Boolean =
    stateVar.now().hasFailed

  /** Gives the file, asking for it if it hasn't loaded, or nothing if it can't be had */
  def load(): Future[Option[T]] =
    loaded match {
      case Some(value) => Future.successful(Some(value))
      case None => loading.getOrElse {
        val previouslyFailed = hasFailed
        stateVar.set(State.Missing(previouslyFailed, loading = true))
        val result = fetch().recover(_ => None).map { result =>
          loading = None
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
}
