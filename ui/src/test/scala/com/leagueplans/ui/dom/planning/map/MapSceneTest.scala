package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.MapScene.{Badge, Focus, Hop, Move, Phase, PlanOrder, Scene, Side}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class MapSceneTest extends AnyFreeSpec with Matchers {
  "MapScene" - {
    "PlanOrder" - {
      "numbers every step depth first, and keeps the located ones in that order" in {
        val (a, b, c, d, e) = (at("a", 0), unlocated("b"), at("c", 1), at("d", 2), unlocated("e"))
        val plan = PlanOrder(forest(List(a, e), Map(a -> List(b, c), c -> List(d))))

        plan.positions shouldBe Map(a.id -> 0, b.id -> 1, c.id -> 2, d.id -> 3, e.id -> 4)
        plan.located.map(l => (l.step, l.position)) shouldBe Vector(a.id -> 0, c.id -> 2, d.id -> 3)
      }
    }

    "Focus" - {
      val (a, b, c, d) = (unlocated("a"), unlocated("b"), unlocated("c"), unlocated("d"))
      val plan = forest(List(a), Map(a -> List(b, c), c -> List(d)))

      "covers a nested step and every step below it" in {
        Focus(plan, PlanOrder(plan), c.id) shouldBe Some(Focus(c.id, 2, 3))
        Focus(plan, PlanOrder(plan), a.id) shouldBe Some(Focus(a.id, 0, 3))
      }

      "covers only the step itself when it has no substeps" in {
        Focus(plan, PlanOrder(plan), b.id) shouldBe Some(Focus(b.id, 1, 1))
      }

      "is empty for a step that isn't in the plan" in {
        Focus(plan, PlanOrder(plan), unlocated("e").id) shouldBe None
      }
    }

    "places" - {
      "merge steps close together on screen, anchored at the first" in {
        // 4 px per tile, so 5 tiles apart is 20 px, within the 26 px radius, and 10 tiles is not
        val (a, b, c) = (at("a", 3200, 3200), at("b", 3205, 3200), at("c", 3210, 3200))
        val places = scene(forest(List(a, b, c))).places

        places.map(p => (p.anchor, p.members)) shouldBe Vector(
          WorldPoint(3200, 3200, 0) -> Vector(0, 1),
          WorldPoint(3210, 3200, 0) -> Vector(2)
        )
      }

      "merge more when zoomed out" in {
        val plan = forest(List(at("a", 3200, 3200), at("b", 3300, 3200)))

        scene(plan, pxPerTile = 4).places.map(_.members) shouldBe Vector(Vector(0), Vector(1))
        scene(plan, pxPerTile = 0.125).places.map(_.members) shouldBe Vector(Vector(0, 1))
      }

      "merge with the nearest step whichever way it is, and not with one further off" in {
        // 6 tiles apart is 24 px, within the 26 px radius, and in the next cell of the grid
        val middle = at("middle", 3200, 3200)
        List((3206, 3200), (3194, 3200), (3200, 3206), (3200, 3194)).foreach { (x, y) =>
          withClue((x, y))(scene(forest(List(middle, at("other", x, y)))).places.size shouldBe 1)
        }
      }

      "are earlier, focused or later than the focused step" in {
        val (a, b, c) = (at("a", 0), at("b", 1), at("c", 2))
        scene(forest(List(a, b, c)), focus = Some(b)).places.map(_.phase) shouldBe
          Vector(Phase.Before, Phase.Focus, Phase.After)
      }

      "are focused when any of their steps is" in {
        val (a, b, c) = (at("a", 0), at("b", 0), at("c", 0))
        scene(forest(List(a, b, c)), focus = Some(b)).places.map(_.phase) shouldBe Vector(Phase.Focus)
      }

      "are later when they have earlier and later steps but no focused ones" in {
        val (a, b, c) = (at("a", 0), at("b", 1), at("c", 0))
        scene(forest(List(a, b, c)), focus = Some(b)).places.map(_.phase) shouldBe
          Vector(Phase.After, Phase.Focus)
      }

      "are all later when nothing is focused" in {
        scene(forest(List(at("a", 0), at("b", 1)))).places.map(_.phase) shouldBe
          Vector(Phase.After, Phase.After)
      }
    }

    "stops" - {
      "number the focused route's places, again each time it comes back" in {
        val (route, a, b, c, d) = (unlocated("route"), at("a", 0), at("b", 1), at("c", 0), at("d", 0))
        val result = scene(forest(List(route), Map(route -> List(a, b, c, d))), focus = Some(route))

        result.places.map(_.stops) shouldBe Vector(Vector(1, 3), Vector(2))
      }

      "aren't numbered when the route makes only one" in {
        val (route, a, b) = (unlocated("route"), at("a", 0), at("b", 0))
        val result = scene(forest(List(route), Map(route -> List(a, b))), focus = Some(route))

        result.places.map(_.stops) shouldBe Vector(Vector.empty)
      }

      "only count the focused route" in {
        val (before, route, a, b, after) = (at("before", 0), unlocated("route"), at("a", 1), at("b", 2), at("after", 1))
        val result = scene(forest(List(before, route, after), Map(route -> List(a, b))), focus = Some(route))

        result.places.map(_.stops) shouldBe Vector(Vector.empty, Vector(1), Vector(2))
      }
    }

    "hops" - {
      "join consecutive located steps at different places, passing over unlocated ones" in {
        val (a, b, c) = (at("a", 0), unlocated("b"), at("c", 1))
        scene(forest(List(a, b, c)), focus = Some(a)).hops shouldBe List(Hop(0, 1, Phase.After))
      }

      "are earlier, focused or later than the focused step" in {
        val (a, b, route, c, d, e) = (at("a", 0), at("b", 1), unlocated("route"), at("c", 2), at("d", 3), at("e", 4))
        scene(forest(List(a, b, route, e), Map(route -> List(c, d))), focus = Some(route)).hops shouldBe List(
          Hop(0, 1, Phase.Before),
          Hop(1, 2, Phase.Before),
          Hop(2, 3, Phase.Focus),
          Hop(3, 4, Phase.After)
        )
      }

      "reach only so many located steps behind and ahead of the focus" in {
        val steps = (0 until 10).map(i => at(i.toString, i)).toList
        scene(forest(steps), focus = Some(steps(5)), behind = 1, ahead = 3).hops shouldBe List(
          Hop(4, 5, Phase.Before),
          Hop(5, 6, Phase.After),
          Hop(6, 7, Phase.After),
          Hop(7, 8, Phase.After)
        )
      }

      "are later from the step before a focused step with no location" in {
        val (a, b, c, d, e) = (at("a", 0), at("b", 1), unlocated("c"), at("d", 2), at("e", 3))
        scene(forest(List(a, b, c, d, e)), focus = Some(c), behind = 2, ahead = 1).hops shouldBe
          List(Hop(0, 1, Phase.Before), Hop(1, 2, Phase.After))
      }

      "leave out moves within a place" in {
        val (a, b, c) = (at("a", 0), at("b", 0), at("c", 1))
        scene(forest(List(a, b, c)), focus = Some(a)).hops shouldBe List(Hop(0, 1, Phase.After))
      }

      "are each drawn once, however often they're made" in {
        val (a, b, c, d) = (at("a", 0), at("b", 1), at("c", 0), at("d", 1))
        scene(forest(List(a, b, c, d)), focus = Some(d)).hops shouldBe
          List(Hop(0, 1, Phase.Before), Hop(1, 0, Phase.Before))
      }

      "are the plan's first moves when nothing is focused, as if the step before the first were" in {
        val steps = (0 until 5).map(i => at(i.toString, i)).toList
        scene(forest(steps), ahead = 3).hops shouldBe List(Hop(0, 1, Phase.After), Hop(1, 2, Phase.After))
      }

      "keep to the right of a move straight back, which RouteLines draws in its own lane" in {
        val (a, b, c) = (at("a", 0), at("b", 1), at("c", 0))
        scene(forest(List(a, b, c)), focus = Some(a)).hops shouldBe List(Hop(0, 1, Phase.After), Hop(1, 0, Phase.After))
      }
    }

    "next" - {
      "is the first move after the focus to somewhere else" in {
        val (a, b, c, d) = (at("a", 0), at("b", 1), at("c", 1), at("d", 2))
        val result = scene(forest(List(a, b, c, d)), focus = Some(b))

        result.next shouldBe Some(2)
        result.nextHop shouldBe Some(Hop(1, 2, Phase.After))
      }

      "leaves from the step before a focused step with no location" in {
        val (a, b, c) = (at("a", 0), unlocated("b"), at("c", 1))
        val result = scene(forest(List(a, b, c)), focus = Some(b))

        result.next shouldBe Some(1)
        result.nextHop shouldBe Some(Hop(0, 1, Phase.After))
      }

      "is known even when it's further ahead than the hops are drawn" in {
        val (a, b) = (at("a", 0), at("b", 1))
        val result = scene(forest(List(a, b)), focus = Some(a), ahead = 0)

        result.hops shouldBe List.empty
        result.nextHop shouldBe Some(Hop(0, 1, Phase.After))
      }

      "has no move when nothing before it has a location" in {
        val (a, b) = (unlocated("a"), at("b", 0))
        val result = scene(forest(List(a, b)), focus = Some(a))

        result.next shouldBe Some(0)
        result.nextHop shouldBe None
      }

      "is nowhere when the rest of the plan stays put" in {
        val (a, b, c) = (at("a", 0), at("b", 1), at("c", 1))
        scene(forest(List(a, b, c)), focus = Some(b)).next shouldBe None
      }

      "is nowhere when nothing is focused" in {
        scene(forest(List(at("a", 0), at("b", 1)))).next shouldBe None
      }

      "is nowhere when the focus has a route, which is highlighted instead" in {
        val (route, a, b, c) = (unlocated("route"), at("a", 0), at("b", 1), at("c", 2))
        val result = scene(forest(List(route, c), Map(route -> List(a, b))), focus = Some(route))

        result.next shouldBe None
        result.nextHop shouldBe None
        result.hops should contain(Hop(1, 2, Phase.After))
      }
    }

    "first" - {
      "is the place of the focused route's first stop" in {
        val (route, a, b) = (unlocated("route"), at("a", 0), at("b", 1))
        scene(forest(List(route), Map(route -> List(a, b))), focus = Some(route)).first shouldBe Some(0)
      }

      "is the focused step's own place when it's a single stop" in {
        val (a, b) = (at("a", 0), at("b", 1))
        scene(forest(List(a, b)), focus = Some(b)).first shouldBe Some(1)
      }

      "is nowhere when the focus has no location" in {
        val (a, b) = (at("a", 0), unlocated("b"))
        scene(forest(List(a, b)), focus = Some(b)).first shouldBe None
      }
    }

    "since" - {
      "is where the plan last was, for a focused step with no location" in {
        val (a, b, c) = (at("a", 0), at("b", 1), unlocated("c"))
        scene(forest(List(a, b, c)), focus = Some(c)).since shouldBe Some(1)
      }

      "is nowhere when the focus has a location, or nothing before it does" in {
        val (a, b, c) = (unlocated("a"), at("b", 0), at("c", 1))
        scene(forest(List(a, b, c)), focus = Some(c)).since shouldBe None
        scene(forest(List(a, b, c)), focus = Some(a)).since shouldBe None
      }
    }

    "pillOf" - {
      "counts the stops after the dot from 1" in {
        MapScene.pillOf(Vector(1, 3)) shouldBe (Vector(2), 0)
        MapScene.pillOf(Vector(2, 5)) shouldBe (Vector(1, 4), 0)
      }

      "shows three stops, and how many more there are" in {
        MapScene.pillOf(Vector(2, 5, 7, 9, 11)) shouldBe (Vector(1, 4, 6), 2)
      }

      "is empty for the dot alone, or an unnumbered place" in {
        MapScene.pillOf(Vector(1)) shouldBe (Vector.empty, 0)
        MapScene.pillOf(Vector.empty) shouldBe (Vector.empty, 0)
      }
    }

    "badges" - {
      "mark both ends of a move off the surface, in the order the route goes each way" in {
        val (a, b, c) = (point("a", 3200, 3200, 0), point("b", 3200, 9600, 0), point("c", 3200, 3200, 0))
        val result = scene(forest(List(a, b, c)), focus = Some(a))

        result.badges.view.mapValues(_.ways).toMap shouldBe Map(0 -> Vector(false, true), 1 -> Vector(false, true))
        result.badges(0).follow.other shouldBe WorldPoint(3200, 9600, 0)
        result.hops shouldBe List(Hop(0, 1, Phase.After), Hop(1, 0, Phase.After))
      }

      "mark a trip upstairs and back at one place" in {
        val (a, b, c) = (point("a", 3200, 3200, 0), point("b", 3200, 3200, 2), point("c", 3200, 3200, 0))
        val result = scene(forest(List(a, b, c)), focus = Some(a))

        result.badges shouldBe Map(0 -> Badge(Vector(true, false), Move(0, WorldPoint(3200, 3200, 2), Atlas.elsewhere, up = true, Phase.After, 0)))
      }

      "follow the first move at or after the focus, else the latest before it" in {
        val moves = List(
          Move(0, WorldPoint(1, 1, 0), Atlas.elsewhere, up = false, Phase.Before, 1),
          Move(0, WorldPoint(2, 2, 0), Atlas.elsewhere, up = true, Phase.Before, 3),
          Move(0, WorldPoint(3, 3, 0), Atlas.elsewhere, up = false, Phase.After, 6)
        )
        MapScene.badges(moves, first = 5)(0).follow.from shouldBe 6
        MapScene.badges(moves, first = 7)(0).follow.from shouldBe 6
        MapScene.badges(moves, first = 2)(0).follow.from shouldBe 3
      }

      "mark both ends of a move to another map with the map, not stairs" in {
        val (a, b) = (at("a", 3210, 3210), at("b", 3210, 9610))
        val result = scene(forest(List(a, b)), focus = Some(a), atlas = TestAtlas.atlas)

        result.badges shouldBe Map.empty
        result.mapBadges.view.mapValues(move => (move.otherView, move.other)).toMap shouldBe Map(
          0 -> (TestAtlas.cellar, WorldPoint(3210, 3210, 0)),
          1 -> (TestAtlas.surface, WorldPoint(3210, 3210, 0))
        )
      }

      "know which end of a move to another map leaves and which arrives" in {
        val (a, b) = (at("a", 3210, 3210), at("b", 3210, 9610))
        val result = scene(forest(List(a, b)), focus = Some(a), atlas = TestAtlas.atlas)

        result.mapBadges.view.mapValues(_.leaves).toMap shouldBe Map(0 -> true, 1 -> false)
      }
    }

    "sides" - {
      "keep places on different maps apart, even where both maps show them at the same spot" in {
        val (a, b) = (at("a", 3210, 3210), at("b", 3210, 9610))
        val result = scene(forest(List(a, b)), atlas = TestAtlas.atlas)

        result.places.map(place => (place.side, place.anchor)) shouldBe Vector(
          (Side(TestAtlas.surface, surface = true), WorldPoint(3210, 3210, 0)),
          (Side(TestAtlas.cellar, surface = true), WorldPoint(3210, 3210, 0))
        )
      }

      "store where each step is in the world, as well as where its map shows it" in {
        val located = PlanOrder(forest(List(at("a", 3210, 9610))), TestAtlas.atlas).located.head
        (located.view, located.point, located.world) shouldBe (TestAtlas.cellar, WorldPoint(3210, 3210, 0), WorldPoint(3210, 9610, 0))
      }

      "split elsewhere between the surface's side of the world and off it" in {
        Side.of(Atlas.elsewhere, WorldPoint(3200, 3200, 0)) shouldBe Side(Atlas.elsewhere, surface = true)
        Side.of(Atlas.elsewhere, WorldPoint(3200, 9600, 0)) shouldBe Side(Atlas.elsewhere, surface = false)
      }
    }

    "upcoming" - {
      "are the places of the located steps within how far ahead hops are drawn" in {
        val steps = (0 until 6).map(i => at(i.toString, i)).toList
        scene(forest(steps), focus = Some(steps(1)), ahead = 2).upcoming shouldBe Set(2, 3)
      }

      "start after a focused step with no location" in {
        val (a, b, c) = (at("a", 0), unlocated("b"), at("c", 1))
        scene(forest(List(a, b, c)), focus = Some(b), ahead = 1).upcoming shouldBe Set(1)
      }

      "are none when nothing is focused" in {
        scene(forest(List(at("a", 0), at("b", 1)))).upcoming shouldBe Set.empty
      }
    }

    "isSurface" - {
      "reaches as far north as the row that dungeons start at" in {
        MapScene.isSurface(WorldPoint(3200, 4159, plane = 0)) shouldBe true
        MapScene.isSurface(WorldPoint(3200, 4160, plane = 0)) shouldBe false
      }

      "leaves out what's south of the game's surface map, such as Cerberus's rooms" in {
        MapScene.isSurface(WorldPoint(3200, 2048, plane = 0)) shouldBe true
        MapScene.isSurface(WorldPoint(3200, 2047, plane = 0)) shouldBe false
        MapScene.isSurface(WorldPoint(1240, 1250, plane = 0)) shouldBe false
      }
    }

    "overview" - {
      "shows the plan's located steps on the side of the surface with more of them" in {
        val (a, b, c) = (at("a", 3200, 3200), at("b", 3200, 9600), at("c", 3300, 3200))
        MapScene.overview(PlanOrder(forest(List(a, b, c)))).map(_.point) shouldBe Vector(a.location.get, c.location.get)
      }

      "shows the plan's located steps on the map with most of them" in {
        val (a, b, c) = (at("a", 3210, 3210), at("b", 3210, 9610), at("c", 3220, 9620))
        MapScene.overview(PlanOrder(forest(List(a, b, c)), TestAtlas.atlas)).map(_.step) shouldBe Vector(b.id, c.id)
      }

      "is empty when nothing is located" in {
        MapScene.overview(PlanOrder(forest(List(unlocated("a"))))) shouldBe Vector.empty
      }
    }

    "framing" - {
      def framing(plan: Forest[Step.ID, Step], focus: Step, atlas: Atlas = Atlas.empty): Vector[WorldPoint] = {
        val order = PlanOrder(plan, atlas)
        MapScene.framing(order, Focus(plan, order, focus.id).get).map(_.world)
      }

      "shows the focused route's located steps" in {
        val (route, a, b, c) = (unlocated("route"), at("a", 0), unlocated("b"), at("c", 1))
        framing(forest(List(route), Map(route -> List(a, b, c))), route) shouldBe
          Vector(a.location.get, c.location.get)
      }

      "keeps to the side of the surface the route starts on" in {
        val (route, a, b, c) = (unlocated("route"), at("a", 3200, 3200), at("b", 3200, 9600), at("c", 3300, 3200))
        framing(forest(List(route), Map(route -> List(a, b, c))), route) shouldBe
          Vector(a.location.get, c.location.get)
      }

      "keeps to the map the route starts on" in {
        val (route, a, b, c) = (unlocated("route"), at("a", 3210, 9610), at("b", 3210, 3210), at("c", 3220, 9620))
        framing(forest(List(route), Map(route -> List(a, b, c))), route, TestAtlas.atlas) shouldBe
          Vector(a.location.get, c.location.get)
      }

      "goes to the last located step before a focus with no location" in {
        val (a, b, c, d) = (at("a", 0), at("b", 1), unlocated("c"), at("d", 2))
        framing(forest(List(a, b, c, d)), c) shouldBe Vector(b.location.get)
      }

      "is empty when nothing before an unlocated focus has a location" in {
        val (a, b) = (unlocated("a"), at("b", 0))
        framing(forest(List(a, b)), a) shouldBe Vector.empty
      }
    }

  }

  /** A step at one of a row of places, far enough apart never to be merged */
  private def at(description: String, place: Int): Step =
    at(description, 3000 + 100 * place, 3200)

  private def at(description: String, x: Int, y: Int): Step =
    Step(description).deepCopy(location = Some(WorldPoint(x, y, plane = 0)))

  private def point(description: String, x: Int, y: Int, plane: Int): Step =
    Step(description).deepCopy(location = Some(WorldPoint(x, y, plane)))

  private def unlocated(description: String): Step =
    Step(description)

  private def forest(roots: List[Step], children: Map[Step, List[Step]] = Map.empty): Forest[Step.ID, Step] = {
    val all = roots ++ children.keys ++ children.values.flatten
    Forest.from(
      all.map(step => step.id -> step).toMap,
      children.map((parent, steps) => parent.id -> steps.map(_.id)),
      roots.map(_.id)
    )
  }

  private def scene(
    plan: Forest[Step.ID, Step],
    focus: Option[Step] = None,
    pxPerTile: Double = 4,
    behind: Int = 5,
    ahead: Int = 5,
    atlas: Atlas = Atlas.empty
  ): Scene = {
    val order = PlanOrder(plan, atlas)
    MapScene(order, focus.flatMap(step => Focus(plan, order, step.id)), pxPerTile, radius = 26, behind, ahead)
  }
}
