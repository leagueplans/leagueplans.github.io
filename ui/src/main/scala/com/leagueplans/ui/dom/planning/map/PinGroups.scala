package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.model.plan.WorldPoint

/** Pins on a map, merged where they'd overlap */
private[map] object PinGroups {
  /** @param point where the pin is, as its view shows it */
  final case class Pin[+T](value: T, view: Int, point: WorldPoint)

  /** @param x the middle of its pins
    * @param pins never empty */
  final case class Group[+T](x: Double, y: Double, pins: Vector[Pin[T]])

  /** How near two pins can be before they merge, in pixels. A merged pin is larger, so takes in more. */
  private val alone = 20
  private val merged = 26

  def apply[T](pins: Iterable[Pin[T]], pxPerTile: Double): Vector[Group[T]] =
    pins.foldLeft(Vector.empty[Group[T]]) { (groups, pin) =>
      val (x, y) = (pin.point.x + 0.5, pin.point.y + 0.5)
      groups.indexWhere(group =>
        Math.hypot(group.x - x, group.y - y) * pxPerTile < (if (group.pins.sizeIs > 1) merged else alone)
      ) match {
        case -1 => groups :+ Group(x, y, Vector(pin))
        case index =>
          val group = groups(index)
          val size = group.pins.size + 1
          groups.updated(index, Group(group.x + (x - group.x) / size, group.y + (y - group.y) / size, group.pins :+ pin))
      }
    }

  /** How many pins each view has, in the views' order */
  def counts(pins: Iterable[Pin[?]], views: List[Int]): List[(Int, Int)] = {
    val byView = pins.groupMapReduce(_.view)(_ => 1)(_ + _)
    (views ++ byView.keys.toList.sorted).distinct.flatMap(view => byView.get(view).map(view -> _))
  }
}
