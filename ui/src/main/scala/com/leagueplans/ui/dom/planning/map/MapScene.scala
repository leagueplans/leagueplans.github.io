package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}

import scala.collection.mutable

/** What the map draws for a plan: every located step, merged into places by how close they are on
  * screen, the hops between places near the focused step, and where the plan goes next after it.
  * Nothing here knows about Leaflet or the DOM.
  *
  * The plan order is worked out again when the plan changes, and the scene when the plan, the
  * focus, the settings or the zoom do. Panning only changes which of the scene's places are drawn.
  */
object MapScene {
  /** Where on the maps a point is: the view it's shown on, and, elsewhere, whether it's on the
    * surface's side of the world or off it. Points on one side can be framed together and joined by
    * lines; between sides, the route jumps.
    */
  final case class Side(view: Int, surface: Boolean)

  object Side {
    /** A game map is one side. Elsewhere, the world's own layout puts most dungeons and other
      * areas off the surface north of it, and a few south of it, far from the surface. */
    def of(view: Int, point: WorldPoint): Side =
      Side(view, view != Atlas.elsewhere || isSurface(point))
  }

  /** @param point where the step is shown, on its view
    * @param position the step's position in the plan, counting every step depth first
    * @param view the map it's shown on
    * @param raw where the step is in the game world, as the plan stores it
    */
  final case class Located(
    step: Step.ID,
    description: String,
    point: WorldPoint,
    position: Int,
    view: Int,
    raw: Option[WorldPoint]
  ) {
    def side: Side = Side.of(view, point)
    def world: WorldPoint = raw.getOrElse(point)
  }

  object PlanOrder {
    def apply(forest: Forest[Step.ID, Step], atlas: Atlas = Atlas.empty): PlanOrder = {
      val located = Vector.newBuilder[Located]
      val positions = Map.newBuilder[Step.ID, Int]
      forest.toList.iterator.zipWithIndex.foreach { (id, position) =>
        positions += id -> position
        forest.nodes.get(id).foreach(step =>
          step.location.foreach { point =>
            val (view, shown) = atlas.project(point)
            located += Located(id, step.description, shown, position, view, Option.when(shown != point)(point))
          }
        )
      }
      PlanOrder(located.result(), positions.result())
    }
  }

  /** @param located the steps with a location, in plan order
    * @param positions every step's position in the plan
    */
  final case class PlanOrder(located: Vector[Located], positions: Map[Step.ID, Int]) {
    /** Where the first located step at or after the position is among the located steps, or the
      * number of located steps if there's none */
    def firstLocatedFrom(position: Int): Int = {
      var low = 0
      var high = located.size
      while (low < high) {
        val middle = (low + high) >>> 1
        if (located(middle).position < position) low = middle + 1 else high = middle
      }
      low
    }
  }

  object Focus {
    def apply(forest: Forest[Step.ID, Step], plan: PlanOrder, step: Step.ID): Option[Focus] =
      plan.positions.get(step).map(start => Focus(step, start, start + descendants(forest, step)))

    private def descendants(forest: Forest[Step.ID, Step], step: Step.ID): Int = {
      var count = 0
      val remaining = mutable.Stack.from(forest.toChildren.getOrElse(step, List.empty))
      while (remaining.nonEmpty) {
        count += 1
        remaining.pushAll(forest.toChildren.getOrElse(remaining.pop(), List.empty))
      }
      count
    }
  }

  /** The focused step and its descendants, which sit together in plan order.
    *
    * @param start the focused step's position in the plan
    * @param end the position of its last descendant, or its own if it has none
    */
  final case class Focus(step: Step.ID, start: Int, end: Int) {
    def phaseOf(position: Int): Phase =
      if (position < start) Phase.Before
      else if (position > end) Phase.After
      else Phase.Focus
  }

  /** Where something is in the plan relative to the focused step */
  enum Phase {
    case Before, Focus, After
  }

  /** Everything is drawn as being after the focus when there isn't one: the whole plan is ahead */
  def phaseOf(position: Int, focus: Option[Focus]): Phase =
    focus.fold(Phase.After)(_.phaseOf(position))

  /** Which phase a place with steps in both shows: the focus, then what's still to come, since
    * that's what the plan is used for */
  private def prominence(phase: Phase): Int =
    phase match {
      case Phase.Focus => 2
      case Phase.After => 1
      case Phase.Before => 0
    }

  /** Steps close enough together on screen to share a marker.
    *
    * @param anchor where the marker goes: its first step's tile
    * @param members where its steps are among the plan's located steps, in plan order
    * @param phase the most prominent of its steps' phases: part of the focus, else after it, else
    *              before it
    * @param stops the stops the focused route makes here, numbered along the route. The route
    *              stops here again each time it comes back from somewhere else. Empty when the
    *              route makes only one stop, since a single number says nothing.
    * @param side where on the maps it is
    */
  final case class Place(
    anchor: WorldPoint,
    members: Vector[Int],
    phase: Phase,
    stops: Vector[Int],
    side: Side
  )

  /** A move between consecutive located steps that are at different places.
    *
    * @param from where the move starts, among the scene's places
    * @param to where it ends, among the scene's places
    */
  final case class Hop(from: Int, to: Int, phase: Phase)

  /** A move to another level: off or onto the surface, or up or down a floor at the same place;
    * or to another map.
    *
    * @param at the place it's marked at, among the scene's places. A move off or onto the surface,
    *           or to another map, is marked at both ends.
    * @param other where the move's other end is shown
    * @param otherView the view the move's other end is shown on
    * @param up whether it goes up: onto the surface, or to a higher floor
    * @param from where the step it starts from is among the plan's located steps
    * @param leaves whether it's marked where it leaves, rather than where it arrives. A move
    *               between floors at one place is marked once, where it leaves.
    */
  final case class Move(at: Int, other: WorldPoint, otherView: Int, up: Boolean, phase: Phase, from: Int, leaves: Boolean = true) {
    /** Whether it goes to another map, rather than another level of this one */
    def betweenMaps(view: Int): Boolean = otherView != view
  }

  /** What a place's badge shows: one stairs icon for each way the route goes there, in the order
    * it first goes each way, and the move a click follows.
    */
  final case class Badge(ways: Vector[Boolean], follow: Move)

  /** @param first the place of the focused route's first stop, where the focus dot goes
    * @param since where the plan last was, for a focused step with nowhere of its own: the place
    *              of the nearest located step before it
    * @param next the place the plan goes to next after the focused step: the first located step
    *             after it that's somewhere else than where the plan is when the focus ends. Only
    *             when the focus is a single stop, or has none: a route is highlighted instead.
    * @param nextHop the move to that place, when there's somewhere the plan comes from. It's among
    *                the hops only when it's within how far ahead they're drawn.
    * @param upcoming the places of the located steps within how far ahead hops are drawn
    * @param badges the badges of places where the drawn stretch of the plan changes level
    * @param mapBadges the move followed by each place's badge for moves to another map
    */
  final case class Scene(
    places: Vector[Place],
    hops: List[Hop],
    first: Option[Int],
    since: Option[Int],
    next: Option[Int],
    nextHop: Option[Hop],
    upcoming: Set[Int],
    badges: Map[Int, Badge],
    mapBadges: Map[Int, Move]
  )

  object Scene {
    val empty: Scene = Scene(
      Vector.empty,
      List.empty,
      first = None,
      since = None,
      next = None,
      nextHop = None,
      upcoming = Set.empty,
      badges = Map.empty,
      mapBadges = Map.empty
    )
  }

  /** What a focused route's pill says: its stops after the first, which is the dot, counted from 1.
    * At most three, and how many more there are.
    */
  def pillOf(stops: Vector[Int]): (Vector[Int], Int) = {
    val after = stops.filter(_ > 1).map(_ - 1)
    (after.take(3), Math.max(0, after.size - 3))
  }

  /** @param pxPerTile the map's scale
    * @param radius how close together, in pixels, steps must be to share a place
    * @param behind how many located steps before the focus have their hops drawn
    * @param ahead how many located steps after the focus have their hops drawn
    */
  def apply(
    plan: PlanOrder,
    focus: Option[Focus],
    pxPerTile: Double,
    radius: Double,
    behind: Int,
    ahead: Int
  ): Scene = {
    val builders = Vector.newBuilder[PlaceBuilder]
    val placeOf = new Array[Int](plan.located.size)
    // The places so far, by their side and the radius-sized cell their anchor is in on screen
    val grid = mutable.Map.empty[(Side, Int, Int), mutable.ArrayBuffer[PlaceBuilder]]
    var placeCount = 0
    var lastStop = -1
    var stops = 0
    var firstStop = Option.empty[Int]

    plan.located.iterator.zipWithIndex.foreach { (located, index) =>
      val (px, py) = (located.point.x * pxPerTile, located.point.y * pxPerTile)
      val (cellX, cellY) = (Math.floor(px / radius).toInt, Math.floor(py / radius).toInt)
      val side = located.side
      // Greedy: a step joins the first place on its side whose anchor is within the radius
      val nearby =
        for {
          dx <- (-1 to 1).iterator
          dy <- (-1 to 1).iterator
          place <- grid.get((side, cellX + dx, cellY + dy)).iterator.flatten
        } yield place
      val place =
        nearby.find { candidate =>
          val (ax, ay) = (candidate.anchor.x * pxPerTile - px, candidate.anchor.y * pxPerTile - py)
          ax * ax + ay * ay <= radius * radius
        }.getOrElse {
          val created = PlaceBuilder(placeCount, located.point, side)
          placeCount += 1
          builders += created
          grid.getOrElseUpdate((side, cellX, cellY), mutable.ArrayBuffer.empty) += created
          created
        }
      place.members += index
      placeOf(index) = place.index

      val phase = phaseOf(located.position, focus)
      if (phase == Phase.Focus) {
        if (place.index != lastStop) {
          stops += 1
          place.stops += stops
          lastStop = place.index
          if (firstStop.isEmpty) firstStop = Some(place.index)
        }
      }
      if (prominence(phase) > prominence(place.phase)) place.phase = phase
    }

    val places = builders.result().map(_.result(numbered = stops > 1))
    // A route has its own moves highlighted, so the next move is then an ordinary one
    val (next, nextHop) =
      if (stops > 1) (None, None)
      else focus.fold((None, None))(nextMove(plan, placeOf, _))
    val upcoming = focus.fold(Set.empty[Int]) { focus =>
      val (_, last) = locatedIn(plan, focus)
      (last until Math.min(plan.located.size, last + ahead)).map(placeOf).toSet
    }
    val since = focus.flatMap { focus =>
      val (first, last) = locatedIn(plan, focus)
      Option.when(first == last && first > 0)(placeOf(first - 1))
    }
    val (from, until, first, last) = window(plan, focus, behind, ahead)
    val drawn = (from until until - 1).toList
    val hopList = drawn.flatMap(i =>
      Option.when(placeOf(i) != placeOf(i + 1))(hop(placeOf, i, first, last))
    ).distinct
    val moves = drawn.flatMap(i => movesAt(plan, placeOf, i, first, last))
    val (mapMoves, levelMoves) = moves.partition(move => move.betweenMaps(places(move.at).side.view))
    Scene(places, hopList, firstStop, since, next, nextHop, upcoming, badges(levelMoves, first), mapBadges(mapMoves, first))
  }

  /** The located steps whose moves are drawn: from before the focus's first as far as behind
    * reaches, until after its last as far as ahead does. With nothing focused, the whole plan is
    * ahead, as if the step before the first were focused.
    *
    * @return from, until, and the focus's first and last located steps, as in [[locatedIn]]
    */
  private def window(plan: PlanOrder, focus: Option[Focus], behind: Int, ahead: Int): (Int, Int, Int, Int) =
    focus match {
      case Some(focus) =>
        val (first, last) = locatedIn(plan, focus)
        (Math.max(0, first - behind), Math.min(plan.located.size, last + ahead), first, last)
      case None =>
        (0, Math.min(plan.located.size, ahead), 0, 0)
    }

  /** The moves to another map or level from the located step at i to the next */
  private def movesAt(plan: PlanOrder, placeOf: Array[Int], i: Int, first: Int, last: Int): List[Move] = {
    val (a, b) = (plan.located(i), plan.located(i + 1))
    val phase = hop(placeOf, i, first, last).phase
    if (a.side != b.side) {
      // Elsewhere, from the surface's side to off it, or back
      val up = a.view == b.view && b.side.surface
      List(Move(placeOf(i), b.point, b.view, up, phase, i), Move(placeOf(i + 1), a.point, a.view, up, phase, i, leaves = false))
    } else if (placeOf(i) == placeOf(i + 1) && a.point.plane != b.point.plane)
      List(Move(placeOf(i), b.point, b.view, up = b.point.plane > a.point.plane, phase, i))
    else
      List.empty
  }

  /** The move each place's badge for moves to other maps follows, chosen as [[badges]] does */
  def mapBadges(moves: List[Move], first: Int): Map[Int, Move] =
    badges(moves, first).view.mapValues(_.follow).toMap

  /** Each place's badge, from the moves marked there. A click follows the move that matters most
    * from the focus: the first at or after the focus's first located step, else the latest before.
    *
    * @param first the focus's first located step, as in [[locatedIn]]
    */
  def badges(moves: List[Move], first: Int): Map[Int, Badge] =
    moves.groupBy(_.at).map { (at, here) =>
      val inOrder = here.sortBy(_.from)
      val follow = inOrder.find(_.from >= first).getOrElse(inOrder.last)
      at -> Badge(inOrder.map(_.up).distinct.toVector, follow)
    }

  private final class PlaceBuilder(val index: Int, val anchor: WorldPoint, side: Side) {
    val members: mutable.Builder[Int, Vector[Int]] = Vector.newBuilder
    var phase: Phase = Phase.Before
    val stops: mutable.Builder[Int, Vector[Int]] = Vector.newBuilder

    def result(numbered: Boolean): Place =
      Place(anchor, members.result(), phase, if (numbered) stops.result() else Vector.empty, side)
  }

  /** The focus's located steps are those from the first until the last, which is none when they're
    * the same */
  private def locatedIn(plan: PlanOrder, focus: Focus): (Int, Int) =
    (plan.firstLocatedFrom(focus.start), plan.firstLocatedFrom(focus.end + 1))

  /** The hop from the located step at i to the next one. It's focused when both are in the focus,
    * and later from the focus's last located step, or from the step before a focus with none,
    * onwards. */
  private def hop(placeOf: Array[Int], i: Int, first: Int, last: Int): Hop = {
    val phase =
      if (i >= first && i + 1 < last) Phase.Focus
      else if (i >= last - 1) Phase.After
      else Phase.Before
    Hop(placeOf(i), placeOf(i + 1), phase)
  }

  private def nextMove(plan: PlanOrder, placeOf: Array[Int], focus: Focus): (Option[Int], Option[Hop]) = {
    val (first, last) = locatedIn(plan, focus)
    if (last == plan.located.size) (None, None)
    // Nothing so far has a location, so the plan comes from nowhere
    else if (last == 0) (Some(placeOf(0)), None)
    else
      (last - 1 until plan.located.size - 1).find(i => placeOf(i) != placeOf(i + 1)) match {
        case Some(i) => (Some(placeOf(i + 1)), Some(hop(placeOf, i, first, last)))
        case None => (None, None)
      }
  }

  /** Whether a point is in the band of rows that holds the surface. In the game's coordinates, most
    * dungeons and other areas off the surface sit north of it, and a few, such as Cerberus's rooms,
    * south of it. */
  def isSurface(point: WorldPoint): Boolean =
    point.y >= 2048 && point.y < 4160

  /** What the map should show of a plan with nothing focused: its located steps on whichever side
    * has the most of them, so that a few dungeon visits don't take the map away from the rest.
    * Empty when nothing is located.
    */
  def overview(plan: PlanOrder): Vector[Located] =
    plan.located.groupBy(_.side).values.maxByOption(_.size).getOrElse(Vector.empty)

  /** What the map should show to follow the focus: the focused route's located steps, or the
    * nearest located step before the focus when it has none. A route that goes between sides keeps
    * only the steps on the same side as its first, since a map shows only one side. Empty when
    * there's nothing to show.
    */
  def framing(plan: PlanOrder, focus: Focus): Vector[Located] = {
    val (first, last) = locatedIn(plan, focus)
    if (first < last) {
      val route = plan.located.slice(first, last)
      route.filter(_.side == route.head.side)
    } else
      plan.located.lift(first - 1).toVector
  }
}
