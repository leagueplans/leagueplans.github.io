package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.{GameMaps, TileIndex, TileKey}
import com.leagueplans.ui.dom.DevMode
import com.leagueplans.uicommon.facades.leaflet.{TileCoords, TileLayer, TileLayerOptions}
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

object PlaneTiles {
  /** Where the map tiles are published: a subdomain of their own, so that nothing published with
    * them could run as the app. In development, Vite serves them at `/map-tiles`, from the live
    * site or from a local render.
    */
  val root: String =
    if (DevMode.isOn) "/map-tiles" else "https://map.leagueplans.com"

  /** The furthest zoom in. Past [[TileKey.nativeZoom]], the native tiles are scaled up. */
  val maxZoom = 5

  /** A transparent pixel, shown where there's no tile */
  private val blank = "data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7"

  /** The tiles that exist, by layer, or nothing if the index can't be loaded */
  type Available = Option[Map[TileIndex.Layer, Set[TileIndex.Position]]]

  /** Where a view's tiles are: its own, each showing only that view, or the world's while there
    * are no game maps */
  def base(view: Int, atlas: Atlas): String =
    if (atlas.hasMaps) s"$root/${GameMaps.directory(view)}" else root

  def loadIndex(base: String): Future[Available] =
    FetchJson(s"$base/${TileIndex.fileName}")
      .map(_.flatMap(_.as[TileIndex].toOption).map(_.tiles.view.mapValues(_.toSet).toMap))
}

/** The map's imagery for one plane of a view.
  *
  * Most of the map has no tile, so the layer asks only for the tiles that the index lists. Without
  * an index it asks for every tile, and one that fails to load leaves the map's background showing.
  */
final class PlaneTiles(base: String, plane: Int, available: PlaneTiles.Available) extends TileLayer(
  s"$base/$plane/{z}/{x}_{y}.png",
  new TileLayerOptions {
    minZoom = TileKey.minZoom
    maxZoom = PlaneTiles.maxZoom
    minNativeZoom = TileKey.minZoom
    maxNativeZoom = TileKey.nativeZoom
    noWrap = true
    errorTileUrl = PlaneTiles.blank
    // No attribution: the page footer credits Jagex for everything from the game
  }
) {
  // Leaflet asks for native tiles when zoomed in past them, so coords.z is always a zoom with tiles
  override def getTileUrl(coords: TileCoords): String =
    available match {
      case Some(tiles) if !tiles.get(TileIndex.Layer(plane, coords.z)).exists(_.contains(TileIndex.Position(coords.x.toInt, coords.y.toInt))) =>
        PlaneTiles.blank
      case _ =>
        super.getTileUrl(coords)
    }
}
