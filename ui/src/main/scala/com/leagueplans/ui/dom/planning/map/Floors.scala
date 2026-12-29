package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileIndex
import com.leagueplans.uicommon.facades.leaflet.LeafletMap
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import io.circe.Json
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.collection.mutable
import scala.concurrent.Future

object Floors {
  /** The tile indexes asked for so far, by where their tiles are. Shared by every map, as each step's
    * small map is a new one. */
  private val indexes = mutable.Map.empty[String, MapFile[PlaneTiles.Tiles]]

  private def index(base: String): MapFile[PlaneTiles.Tiles] =
    indexes.getOrElseUpdate(base, PlaneTiles.index(base))

  private[map] def readIndex(json: Json): Option[PlaneTiles.Tiles] =
    json.as[TileIndex].toOption.map(_.tiles.view.mapValues(_.toSet).toMap)
}

/** The map's imagery for the view and floor on show. Upper floors are sparse, so the ground floor
  * stays underneath them, faded, to keep one's bearings.
  *
  * A view's tiles aren't shown until its tile index has loaded, or failed to. Each index is kept
  * once it has loaded. One that failed is asked for again when its view is next shown, as [[MapFile]]
  * says.
  */
final class Floors(map: LeafletMap) {
  import Floors.index

  private val base = Var(Option.empty[String])
  private var plane = 0
  private var ground = Option.empty[PlaneTiles]
  /** The floor on show, when that isn't the ground */
  private var upper = Option.empty[PlaneTiles]
  /** Whether the tiles on show were drawn without their index, so each is asked for, whether it exists
    * or not */
  private var withoutIndex = false

  /** Whether the index of the view on show couldn't be loaded */
  val indexFailed: Signal[Boolean] =
    base.signal.flatMapSwitch(_.fold(Signal.fromValue(false))(index(_).state.map(_.hasFailed)))

  /** @param newBase where the view's tiles are, as [[PlaneTiles.base]] says */
  def show(newBase: String, newPlane: Int): Unit =
    if (!base.now().contains(newBase) || newPlane != plane) {
      val baseChanged = !base.now().contains(newBase)
      base.set(Some(newBase))
      plane = newPlane
      if (baseChanged) {
        clear()
        index(newBase).load().foreach(_ => if (base.now().contains(newBase)) refresh())
      } else if (ground.nonEmpty)
        refresh()
    }

  /** Asks again for the index of the view on show, if its tiles were drawn without it, such as when
    * the map is opened again
    *
    * @param force asks even if it has only just failed to load
    */
  def retry(force: Boolean): Future[Unit] =
    base.now().filter(_ => withoutIndex) match {
      case None => Future.unit
      case Some(current) =>
        index(current).load(force).map(result => if (result.nonEmpty && base.now().contains(current)) refresh())
    }

  /** Which tiles a view has, as [[PlaneTiles.base]] says where they are */
  def tiles(base: String): Future[PlaneTiles.Available] =
    index(base).load()

  /** Takes the tiles off the map, and draws no more when an index that's still loading arrives. Call it
    * before the map itself is removed, as Leaflet can't add tiles to a map that's gone. */
  def remove(): Unit = {
    base.set(None)
    clear()
  }

  private def clear(): Unit = {
    (ground ++ upper).foreach(_.remove())
    ground = None
    upper = None
    withoutIndex = false
  }

  private def refresh(): Unit =
    base.now().foreach { base =>
      val available = index(base).loaded
      if (withoutIndex && available.nonEmpty) clear()
      withoutIndex = available.isEmpty
      if (ground.isEmpty) ground = Some(new PlaneTiles(base, plane = 0, available).addTo(map))
      upper.foreach(_.remove())
      upper = Option.when(plane > 0)(new PlaneTiles(base, plane, available).addTo(map))
      ground.foreach(_.setOpacity(if (plane > 0) 0.45 else 1))
    }
}
