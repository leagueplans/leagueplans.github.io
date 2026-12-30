package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.plans.actions.AsyncButton
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.laminar.api.{L, textToTextNode}
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Over the map when the tile index of what's on show couldn't be loaded, and nor could the game's
  * maps or any pictures, most likely because the site they come from can't be reached, so there's
  * nothing to see. */
object MapUnavailable {
  /** Whether to say so
    *
    * @param indexFailed whether the tile index of what's on show couldn't be loaded, which without
    *                    the game's maps is the world's
    * @param nothingLoaded whether none of the pictures of what's on show could be loaded
    */
  def isShown(indexFailed: Signal[Boolean], nothingLoaded: Signal[Boolean]): Signal[Boolean] =
    Signal.combine(Atlas.file.state, indexFailed, nothingLoaded).map(isUnavailable).distinct

  private[map] def isUnavailable(maps: MapFile.State[Atlas], indexFailed: Boolean, nothingLoaded: Boolean): Boolean =
    indexFailed && (maps.hasFailed || nothingLoaded)

  /** @param retry asks for both again, and is done once each has loaded or failed to */
  def apply(retry: () => Future[Unit]): L.Div =
    L.div(
      L.cls(Styles.unavailable),
      L.role("alert"),
      L.div(L.cls(Styles.title), "The map couldn't be loaded"),
      AsyncButton("Try again", () => EventStream.fromFuture(retry())).amend(L.cls(Styles.button))
    )

  @js.native @JSImport("/styles/planning/map/mapUnavailable.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val unavailable: String = js.native
    val title: String = js.native
    val button: String = js.native
  }
}
