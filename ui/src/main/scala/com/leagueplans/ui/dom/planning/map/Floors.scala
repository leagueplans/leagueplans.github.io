package com.leagueplans.ui.dom.planning.map

import com.leagueplans.uicommon.facades.leaflet.LeafletMap
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.collection.mutable
import scala.concurrent.Future

/** The map's imagery for the view and floor on show. Upper floors are sparse, so the ground floor
  * stays underneath them, faded, to keep one's bearings.
  *
  * A view's tiles aren't shown until its tile index has loaded, or failed to. Each index is loaded
  * once, the first time its view is shown.
  */
final class Floors(map: LeafletMap) {
  private var base = Option.empty[String]
  private var plane = 0
  private val indexes = mutable.Map.empty[String, PlaneTiles.Available]
  private val loading = mutable.Map.empty[String, Future[PlaneTiles.Available]]
  private var ground = Option.empty[PlaneTiles]
  /** The floor on show, when that isn't the ground */
  private var upper = Option.empty[PlaneTiles]

  /** @param newBase where the view's tiles are, as [[PlaneTiles.base]] says */
  def show(newBase: String, newPlane: Int): Unit =
    if (!base.contains(newBase) || newPlane != plane) {
      val baseChanged = !base.contains(newBase)
      base = Some(newBase)
      plane = newPlane
      if (baseChanged) {
        (ground ++ upper).foreach(_.remove())
        ground = None
        upper = None
      }
      if (indexes.contains(newBase)) refresh()
      else index(newBase).foreach(_ => if (base.contains(newBase)) refresh())
    }

  /** Which tiles a view has, as [[PlaneTiles.base]] says where they are, loaded once */
  def index(base: String): Future[PlaneTiles.Available] =
    indexes.get(base).fold(
      loading.getOrElseUpdate(base, PlaneTiles.loadIndex(base).map { result =>
        indexes(base) = result
        loading -= base
        result
      })
    )(Future.successful)

  private def refresh(): Unit =
    for {
      base <- base
      available <- indexes.get(base)
    } {
      if (ground.isEmpty) ground = Some(new PlaneTiles(base, plane = 0, available).addTo(map))
      upper.foreach(_.remove())
      upper = Option.when(plane > 0)(new PlaneTiles(base, plane, available).addTo(map))
      ground.foreach(_.setOpacity(if (plane > 0) 0.45 else 1))
    }
}
