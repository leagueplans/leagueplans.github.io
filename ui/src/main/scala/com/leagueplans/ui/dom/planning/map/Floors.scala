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
  private[map] def readIndex(json: Json): Option[PlaneTiles.Tiles] =
    json.as[TileIndex].toOption.map(_.tiles.view.mapValues(_.toSet).toMap)
}

/** The map's imagery for the view and floor on show. Upper floors are sparse, so the ground floor
  * stays underneath them, faded, to keep one's bearings.
  *
  * A view's tiles aren't shown until its tile index has loaded, or failed to. Each index is kept
  * once it has loaded. One that failed is asked for again when its view is next shown.
  */
final class Floors(map: LeafletMap) {
  private val base = Var(Option.empty[String])
  private var plane = 0
  private val indexes = mutable.Map.empty[String, MapFile[PlaneTiles.Tiles]]
  private var ground = Option.empty[PlaneTiles]
  /** The floor on show, when that isn't the ground */
  private var upper = Option.empty[PlaneTiles]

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

  /** Asks again for the index of the view on show, if it couldn't be loaded, such as when the map is
    * opened again. Until then every tile is asked for, whether it exists or not. */
  def retry(): Future[Unit] =
    base.now().filter(index(_).hasFailed) match {
      case None => Future.unit
      case Some(current) =>
        index(current).load().map(result => if (result.nonEmpty && base.now().contains(current)) { clear(); refresh() })
    }

  /** Which tiles a view has, as [[PlaneTiles.base]] says where they are */
  def tiles(base: String): Future[PlaneTiles.Available] =
    index(base).load()

  private def index(base: String): MapFile[PlaneTiles.Tiles] =
    indexes.getOrElseUpdate(base, PlaneTiles.index(base))

  private def clear(): Unit = {
    (ground ++ upper).foreach(_.remove())
    ground = None
    upper = None
  }

  private def refresh(): Unit =
    base.now().foreach { base =>
      val available = index(base).loaded
      if (ground.isEmpty) ground = Some(new PlaneTiles(base, plane = 0, available).addTo(map))
      upper.foreach(_.remove())
      upper = Option.when(plane > 0)(new PlaneTiles(base, plane, available).addTo(map))
      ground.foreach(_.setOpacity(if (plane > 0) 0.45 else 1))
    }
}
