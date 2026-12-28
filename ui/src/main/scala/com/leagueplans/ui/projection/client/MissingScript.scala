package com.leagueplans.ui.projection.client

import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.scalajs.js
import scala.util.Success

/** Notices when a worker can't start because its script has gone. Updating the site removes the
  * scripts of the version before, which a tab that was already open still asks for. */
private[client] object MissingScript {
  private val notFound = 404

  /** Whether the worker's script has gone. The browser gives the same event for that as for a lost
    * connection, or an error thrown inside the worker, so the script is asked for again to tell.
    *
    * @param fetchStatus asks for the script, and gives the HTTP status of the answer
    */
  def of(worker: dom.EventTarget, fetchStatus: () => js.Promise[Int]): Signal[Boolean] = {
    val missing = Var(false)
    val listener: js.Function1[dom.Event, Unit] = _ =>
      fetchStatus().toFuture.onComplete {
        case Success(`notFound`) => missing.set(true)
        case _ => ()
      }
    worker.addEventListener("error", listener)
    missing.signal
  }

  /** Asks for a script past the browser's cache, which could still have one that's gone */
  def fetchStatus(url: String): js.Promise[Int] =
    dom.fetch(url, new dom.RequestInit { cache = dom.RequestCache.`no-store` }).`then`[Int](_.status)
}
