package com.leagueplans.ui.projection.client

import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.scalajs.js
import scala.util.Success

/** Why a worker can't start, so that nothing sent to it will ever be answered */
enum WorkerFailure {
  /** Its script has gone. Updating the site removes the scripts of the version before, which a tab that
    * was already open still asks for. */
  case ScriptMissing

  /** Its script or the game data couldn't be loaded, such as after a lost connection */
  case NotLoaded
}

object WorkerFailure {
  private val notFound = 404

  /** Why the worker failed to start, if it did. The browser gives the same event for a script that's gone,
    * a lost connection, and an error thrown inside the worker, so the script is asked for again to tell. A
    * worker that has sent something had started, so its errors don't count unless its script has gone.
    *
    * @param fetchStatus asks for the script, and gives the HTTP status of the answer
    */
  private[client] def of(worker: dom.EventTarget, fetchStatus: () => js.Promise[Int]): Signal[Option[WorkerFailure]] = {
    val failure = Var(Option.empty[WorkerFailure])
    var hasStarted = false
    val onMessage: js.Function1[dom.Event, Unit] = _ => hasStarted = true
    val onError: js.Function1[dom.Event, Unit] = _ =>
      fetchStatus().toFuture.onComplete {
        case Success(`notFound`) => failure.set(Some(ScriptMissing))
        case _ => if (!hasStarted) failure.set(Some(NotLoaded))
      }
    worker.addEventListener("message", onMessage)
    worker.addEventListener("error", onError)
    failure.signal
  }

  /** Asks for a script past the browser's cache, which could still have one that's gone */
  private[client] def fetchStatus(url: String): js.Promise[Int] =
    dom.fetch(url, new dom.RequestInit { cache = dom.RequestCache.`no-store` }).`then`[Int](_.status)
}
