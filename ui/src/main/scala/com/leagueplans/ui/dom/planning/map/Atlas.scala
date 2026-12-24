package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.{GameMap, GameMapLocator, GameMaps}
import com.leagueplans.ui.dom.planning.map.Camera.Area
import com.leagueplans.ui.model.plan.WorldPoint
import com.raquo.airstream.core.{EventStream, Signal}
import io.circe.Json
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

object Atlas {
  /** The view of the world as it is, for points on none of the game's maps */
  val elsewhere: Int = GameMaps.elsewhere

  /** No game maps: everything is elsewhere, in the world's own layout, as before there were maps */
  val empty: Atlas = Atlas(GameMaps(List.empty, List.empty))

  /** The game's maps, published with the tiles. The map works without them. */
  private[map] val file: MapFile[Atlas] =
    MapFile.from(s"${PlaneTiles.root}/${GameMaps.fileName}")(read)

  /** Asks for the game's maps, again if they couldn't be loaded before. For when a map opens. */
  def load(): Future[Unit] =
    file.load().map(_ => ())

  /** The game's maps, or none until they've loaded, for what follows them. They're asked for once the
    * signal is first used, rather than when it's made. */
  val signal: Signal[Atlas] =
    Signal.fromValue(()).flatMapSwitch { _ =>
      file.loadOnce()
      file.state.map(_.toOption.getOrElse(empty)).distinct
    }

  /** Each time the game's maps are asked for and can't be loaded */
  def failures: EventStream[Unit] =
    file.state.changes.collect { case MapFile.State.Missing(true, false) => () }

  /** The game maps if they have loaded, else none, for text that can't wait for them */
  def loaded: Atlas =
    file.loaded.getOrElse(empty)

  private[map] def read(json: Json): Option[Atlas] =
    json.as[GameMaps].toOption.map(Atlas(_))
}

/** The game's own maps, and where the plan's points are on them. A map is a view: the map's id,
  * or [[Atlas.elsewhere]] for a point on none of them, which is shown in the world's own layout.
  */
final class Atlas(val maps: GameMaps) {
  private val locator = GameMapLocator(maps.maps)
  private val byID = maps.maps.map(map => map.id -> map).toMap

  /** The views to choose between: the surface first, the rest by name, then elsewhere. Empty when
    * there are no game maps, since there's nothing to choose. */
  val views: List[Int] =
    if (maps.maps.isEmpty) List.empty
    else {
      val (surface, rest) = maps.maps.partition(_.surface)
      (surface ++ rest.sortBy(_.name)).map(_.id) :+ Atlas.elsewhere
    }

  def name(view: Int): String =
    byID.get(view).fold("Elsewhere")(_.name)

  /** Whether there are game maps, each with tiles of its own, elsewhere included. Without them,
    * everything is shown on the world's tiles. */
  def hasMaps: Boolean =
    byID.nonEmpty

  def isSurface(view: Int): Boolean =
    byID.get(view).exists(_.surface)

  def floors(view: Int): Int =
    byID.get(view).fold(4)(map => if (map.surface) 4 else map.floors)

  /** Which view a point in the world is on, and where it's shown there */
  def project(point: WorldPoint): (Int, WorldPoint) =
    locator.locate(point.x, point.y, point.plane)
      .fold((Atlas.elsewhere, point))(shown => (shown.map, WorldPoint(shown.x, shown.y, shown.plane)))

  /** Where in the world a point shown on a view is, if the view shows anything there */
  def unproject(view: Int, point: WorldPoint): Option[WorldPoint] =
    if (view == Atlas.elsewhere) Some(point)
    else locator.unlocate(GameMap.Point(view, point.x, point.y, point.plane)).map((x, y, plane) => WorldPoint(x, y, plane))

  /** The bounds of what a map shows, as it shows it, or nothing for elsewhere, which is spread
    * across the world */
  def extent(view: Int): Option[Area] =
    byID.get(view).flatMap { map =>
      val pieces = map.squares.map((_, GameMap.squareSize)) ++ map.zones.map((_, GameMap.zoneSize))
      Option.when(pieces.nonEmpty)(Area(
        west = pieces.map((piece, _) => piece.displayX).min,
        south = pieces.map((piece, _) => piece.displayY).min,
        east = pieces.map((piece, size) => piece.displayX + size).max,
        north = pieces.map((piece, size) => piece.displayY + size).max
      ))
    }

  /** Where the game opens a view */
  def start(view: Int): Option[WorldPoint] =
    byID.get(view).map(map => WorldPoint(map.start.x, map.start.y, map.start.plane))

  /** The entrances on a view that the game links to another map */
  def linksFrom(view: Int): List[GameMap.Link] =
    maps.links.filter(_.from.map == view)
}
