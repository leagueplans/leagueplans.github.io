package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.MapScene.{Focus, Located, Phase, Place, PlanOrder}
import com.leagueplans.ui.model.plan.WorldPoint

/** What a place's card lists: its steps as visits, a run of steps one after another at the place
  * being one visit, and which of them the card opens on.
  */
object PlaceVisits {
  /** @param members where its steps are among the plan's located steps, in plan order
    * @param phases each step's phase
    * @param gap how many steps elsewhere the plan makes since the place's visit before this one
    * @param stop the focused route's stop this visit makes, counted from 1, when it's on the route
    */
  final case class Visit(members: Vector[Int], phases: Vector[Phase], gap: Int, stop: Option[Int]) {
    def onRoute: Boolean = phases.contains(Phase.Focus)

    /** Earlier only when all of it is: a visit that the focus is part of is on the route */
    def phase: Phase =
      if (onRoute) Phase.Focus
      else if (phases.forall(_ == Phase.Before)) Phase.Before
      else Phase.After

    /** The steps on the focused route, first and last */
    def routeSpan: Option[(Int, Int)] = {
      val onIt = members.indices.filter(phases(_) == Phase.Focus)
      Option.when(onIt.nonEmpty)((members(onIt.head), members(onIt.last)))
    }
  }

  /** How many visits the card shows after the one it opens on, before offering the rest */
  private val after = 2

  def apply(place: Place, plan: PlanOrder, focus: Option[Focus]): Vector[Visit] = {
    val runs = Vector.newBuilder[Vector[Int]]
    var current = Vector.empty[Int]
    place.members.foreach { index =>
      if (current.nonEmpty && current.last + 1 != index) {
        runs += current
        current = Vector.empty
      }
      current :+= index
    }
    if (current.nonEmpty) runs += current
    // The place's stops are numbered in the order the route makes them, and a route that makes
    // only one stop has no numbers: that stop is the dot
    val stops = place.stops.iterator
    var previous = Option.empty[Int]
    runs.result().map { members =>
      val phases = members.map(index => MapScene.phaseOf(plan.located(index).position, focus))
      val stop =
        Option.when(phases.contains(Phase.Focus))(if (stops.hasNext) stops.next() else 1)
      val gap = previous.fold(0)(members.head - _ - 1)
      previous = Some(members.last)
      Visit(members, phases, gap, stop)
    }
  }

  /** The visit the card opens on: the first on the focused route, else the first after the focus,
    * else the last. With nothing focused, every visit is after it.
    */
  def nearest(visits: Vector[Visit]): Int = {
    val onRoute = visits.indexWhere(_.onRoute)
    if (onRoute >= 0) onRoute
    else {
      val later = visits.indexWhere(_.phase == Phase.After)
      if (later >= 0) later else visits.size - 1
    }
  }

  /** The visits the card shows before it's asked for more: the one it opens on and two after,
    * and one before it as well when the opening visit is on the focused route, so that the card
    * says where the place was last visited.
    */
  def window(visits: Vector[Visit]): Range = {
    val opening = nearest(visits)
    val start = if (visits.lift(opening).exists(_.onRoute)) Math.max(0, opening - 1) else Math.max(0, opening)
    start until Math.min(visits.size, opening + after + 1)
  }

  /** What's shared by the start of every list, such as the ancestors of a visit's steps, top level
    * first: the path the visit sits on in the plan.
    */
  def commonPrefix[T](lists: Seq[List[T]]): List[T] =
    lists.reduceOption((a, b) => a.lazyZip(b).takeWhile(_ == _).map((x, _) => x).toList).getOrElse(List.empty)

  /** Which of the scene's places a pinned card now shows, after zooming has merged or split
    * markers: the one holding its steps, or if they're now split up, the one holding a step on the
    * focused route, else the one nearest where the card pointed.
    *
    * @param pinned where the pinned card's steps are among the plan's located steps
    * @param at where the card pointed
    */
  def pinnedPlace(places: Vector[Place], pinned: Set[Int], at: WorldPoint): Option[Int] = {
    val holding = places.indices.filter(index => places(index).members.exists(pinned))
    holding.find(places(_).phase == Phase.Focus)
      .orElse(holding.minByOption { index =>
        val anchor = places(index).anchor
        Math.hypot((anchor.x - at.x).toDouble, (anchor.y - at.y).toDouble)
      })
  }

  /** How a move goes somewhere other than across one floor of one map */
  enum Change {
    /** Off or onto the surface, or up or down a floor, and whether it goes up */
    case Level(up: Boolean)
    /** To another of the game's maps, or to or from elsewhere */
    case Map(view: Int)
  }

  /** Whether a move between the steps changes map or level, and how */
  def change(from: Located, to: Located): Option[Change] =
    if (from.view != to.view) Some(Change.Map(to.view))
    else if (from.side != to.side) Some(Change.Level(up = to.side.surface))
    else Option.when(from.point.plane != to.point.plane)(Change.Level(up = to.point.plane > from.point.plane))
}
