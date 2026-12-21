package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.model.plan.WorldPoint

/** How a step's location is written out: its game coordinates, and where they are when that isn't
  * the surface's ground floor
  */
object PointText {
  def coordinates(point: WorldPoint): String =
    s"${point.x}, ${point.y}"

  /** Such as "floor 1, Lumbridge Castle", or nothing on the surface's ground floor. The floor is
    * counted as the map the point is on counts it. A point on none of the game's maps is
    * "underground" when it's off the surface's side of the world.
    */
  def whereabouts(point: WorldPoint, atlas: Atlas): Option[String] = {
    val (view, shown) = atlas.project(point)
    val where =
      if (atlas.isSurface(view)) None
      else if (view == Atlas.elsewhere) Option.unless(MapScene.isSurface(point))("underground")
      else Some(atlas.name(view))
    Option(List(Option.when(shown.plane > 0)(s"floor ${shown.plane}"), where).flatten.mkString(", ")).filter(_.nonEmpty)
  }

  def apply(point: WorldPoint, atlas: Atlas): String =
    (coordinates(point) :: whereabouts(point, atlas).toList).mkString(", ")
}
