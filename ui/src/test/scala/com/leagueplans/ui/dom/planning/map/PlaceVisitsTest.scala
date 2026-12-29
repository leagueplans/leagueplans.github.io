package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.MapScene.{Focus, Located, Phase, Place, PlanOrder}
import com.leagueplans.ui.dom.planning.map.PlaceVisits.{Change, Visit}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PlaceVisitsTest extends AnyFreeSpec with Matchers {
  "PlaceVisits" - {
    "visits" - {
      "split a place's steps where the plan leaves and comes back, counting the steps elsewhere" in {
        val (a, b, c, d, e) = (at("a", 0), at("b", 0), at("c", 1), at("d", 2), at("e", 0))
        visits(forest(List(a, b, c, d, e)), focus = None) shouldBe Vector(
          Visit(Vector(0, 1), Vector(Phase.After, Phase.After), gap = 0, stop = None),
          Visit(Vector(4), Vector(Phase.After), gap = 2, stop = None)
        )
      }

      "split them even if the plan only makes one stop elsewhere" in {
        val (a, b, c) = (at("a", 0), at("b", 1), at("c", 0))
        visits(forest(List(a, b, c)), focus = None).map(visit => (visit.members, visit.gap)) shouldBe
          Vector((Vector(0), 0), (Vector(2), 1))
      }

      "keep steps in a row together, whatever their phase" in {
        val (a, b, c) = (at("a", 0), at("b", 0), at("c", 0))
        visits(forest(List(a, b, c)), focus = Some(b)) shouldBe Vector(
          Visit(Vector(0, 1, 2), Vector(Phase.Before, Phase.Focus, Phase.After), gap = 0, stop = Some(1))
        )
      }

      "carry the focused route's stop numbers, in order" in {
        val (route, a, b, c) = (unlocated("route"), at("a", 1), at("b", 0), at("c", 1))
        val result = visits(forest(List(route), Map(route -> List(a, b, c))), focus = Some(route), place = 1)

        result.map(_.stop) shouldBe Vector(Some(2))
      }

      "carry stop 1, the dot, when the route makes only the one stop" in {
        val (route, a, b) = (unlocated("route"), at("a", 0), at("b", 0))
        visits(forest(List(route), Map(route -> List(a, b))), focus = Some(route)).map(_.stop) shouldBe Vector(Some(1))
      }

      "are earlier only when all their steps are" in {
        val visit = Visit(Vector(0, 1), Vector(Phase.Before, Phase.After), gap = 0, stop = None)
        visit.phase shouldBe Phase.After
        visit.copy(phases = Vector(Phase.Before, Phase.Before)).phase shouldBe Phase.Before
        visit.copy(phases = Vector(Phase.Before, Phase.Focus)).phase shouldBe Phase.Focus
      }

      "know the span of their steps on the focused route" in {
        Visit(Vector(3, 4, 5, 6), Vector(Phase.Before, Phase.Focus, Phase.Focus, Phase.After), 0, Some(1)).routeSpan shouldBe
          Some((4, 5))
        Visit(Vector(3), Vector(Phase.After), 0, None).routeSpan shouldBe None
      }
    }

    "nearest" - {
      "is the first visit on the focused route" in {
        PlaceVisits.nearest(Vector(visit(Phase.Before), visit(Phase.Focus), visit(Phase.After), visit(Phase.Focus))) shouldBe 1
      }

      "is the first after the focus when none is on its route" in {
        PlaceVisits.nearest(Vector(visit(Phase.Before), visit(Phase.Before), visit(Phase.After))) shouldBe 2
      }

      "is the last when every visit is earlier" in {
        PlaceVisits.nearest(Vector(visit(Phase.Before), visit(Phase.Before))) shouldBe 1
      }
    }

    "window" - {
      "shows one visit before one on the focused route, and two after" in {
        val all = Vector.fill(3)(visit(Phase.Before)) ++ Vector(visit(Phase.Focus)) ++ Vector.fill(5)(visit(Phase.After))
        PlaceVisits.window(all) shouldBe (2 until 6)
      }

      "starts at the first later visit when the focus is elsewhere" in {
        val all = Vector.fill(4)(visit(Phase.Before)) ++ Vector.fill(5)(visit(Phase.After))
        PlaceVisits.window(all) shouldBe (4 until 7)
      }

      "stays within the visits" in {
        PlaceVisits.window(Vector(visit(Phase.Focus))) shouldBe (0 until 1)
        PlaceVisits.window(Vector(visit(Phase.Before), visit(Phase.Before))) shouldBe (1 until 2)
      }
    }

    "commonPrefix" - {
      "is what every list starts with" in {
        PlaceVisits.commonPrefix(List(List(1, 2, 3), List(1, 2, 4), List(1, 2))) shouldBe List(1, 2)
      }

      "is empty for no lists, or lists with different starts" in {
        PlaceVisits.commonPrefix(List.empty[List[Int]]) shouldBe List.empty
        PlaceVisits.commonPrefix(List(List(1), List(2))) shouldBe List.empty
      }
    }

    "pinnedPlace" - {
      val near = WorldPoint(3200, 3200, 0)

      "is the place holding the pinned steps" in {
        val places = Vector(place(Vector(0), 3000), place(Vector(1, 2), 3200))
        PlaceVisits.pinnedPlace(places, Set(1), near) shouldBe Some(1)
      }

      "keeps the piece on the focused route when the steps are split up" in {
        val places = Vector(place(Vector(0), 3200), place(Vector(1), 3300, Phase.Focus))
        PlaceVisits.pinnedPlace(places, Set(0, 1), near) shouldBe Some(1)
      }

      "keeps the piece nearest where the card pointed otherwise" in {
        val places = Vector(place(Vector(0), 3300), place(Vector(1), 3210))
        PlaceVisits.pinnedPlace(places, Set(0, 1), near) shouldBe Some(1)
      }

      "is nowhere once the steps are gone" in {
        PlaceVisits.pinnedPlace(Vector(place(Vector(0), 3200)), Set(5), near) shouldBe None
      }
    }

    "change" - {
      def change(from: WorldPoint, to: WorldPoint, atlas: Atlas = Atlas.empty): Option[Change] = {
        def located(point: WorldPoint): Located = {
          val (view, shown) = atlas.project(point)
          Located(Step.ID.generate(), "", shown, position = 0, view, raw = None)
        }
        PlaceVisits.change(located(from), located(to))
      }
      val surface = WorldPoint(3200, 3200, 0)

      "is down off the surface, and up onto it, elsewhere" in {
        change(surface, WorldPoint(3200, 9600, 0)) shouldBe Some(Change.Level(up = false))
        change(WorldPoint(3200, 9600, 0), surface) shouldBe Some(Change.Level(up = true))
      }

      "is up or down a floor" in {
        change(surface, surface.copy(plane = 2)) shouldBe Some(Change.Level(up = true))
        change(surface.copy(plane = 1), surface) shouldBe Some(Change.Level(up = false))
      }

      "is to another map" in {
        change(WorldPoint(3210, 3210, 0), WorldPoint(3210, 9610, 1), TestAtlas.atlas) shouldBe Some(Change.Map(TestAtlas.cellar))
      }

      "is nothing on one level" in {
        change(surface, WorldPoint(3300, 3300, 0)) shouldBe None
      }
    }
  }

  private def visit(phase: Phase): Visit =
    Visit(Vector(0), Vector(phase), gap = 0, stop = Option.when(phase == Phase.Focus)(1))

  private def place(members: Vector[Int], x: Int, phase: Phase = Phase.After): Place =
    Place(WorldPoint(x, 3200, 0), members, phase, stops = Vector.empty, MapScene.Side(Atlas.elsewhere, surface = true))

  /** The visits at the scene's place, by its index */
  private def visits(plan: Forest[Step.ID, Step], focus: Option[Step], place: Int = 0): Vector[Visit] = {
    val order = PlanOrder(plan)
    val resolved = focus.flatMap(step => Focus(plan, order, step.id))
    val scene = MapScene(order, resolved, pxPerTile = 4, radius = 26, behind = 5, ahead = 5)
    PlaceVisits(scene.places(place), order, resolved)
  }

  /** A step at one of a row of places, far enough apart never to be merged */
  private def at(description: String, place: Int): Step =
    Step(description).deepCopy(location = Some(WorldPoint(3000 + 100 * place, 3200, plane = 0)))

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
}
