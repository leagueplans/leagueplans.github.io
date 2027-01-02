package com.leagueplans.ui.projection.calculation

import com.leagueplans.common.model.Skill
import com.leagueplans.common.model.Skill.*
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.{Exp, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player}
import com.leagueplans.ui.projection.model.Projection
import com.leagueplans.ui.model.player.shop.Purchases
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}

final class ProjectorTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val cache = Cache(Set.empty, Set.empty, Set.empty, Set.empty, Set.empty)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  /** A step that gains 1 xp in a skill of its own, so that the xp says how many times it was played */
  private def step(skill: Skill, reps: Repetitions): Step =
    Step(
      Step.ID.fromString(skill.toString),
      StepDetails(skill.toString).copy(directEffects = EffectList(List(Effect.GainExp(skill, 1, Exp(1)))), repetitions = reps)
    )

  private def step(skill: Skill, reps: Int): Step =
    step(skill, Repetitions.Fixed(reps))

  private def forest(roots: List[Step], children: (Step, List[Step])*): Forest[Step.ID, Step] =
    Forest.from(
      (roots ++ children.flatMap(_._2)).map(s => s.id -> s).toMap,
      children.map((parent, substeps) => parent.id -> substeps.map(_.id)).toMap,
      roots.map(_.id)
    )

  private def project(forest: Forest[Step.ID, Step], focus: Option[Step]): Future[Projection] =
    new Projector(player, EffectResolver(List.empty, _ => 0, cache, Purchases.none), cache)
      .computeAsync(forest, focus.map(_.id), new AbortController().signal)
      .map(_.get)

  /** How many times each step was played */
  private def played(player: Player): Map[Skill, Int] =
    player.stats.raw.view.mapValues(_.raw / 10).filter(_._2 > 0).toMap

  "Projector" - {
    "for a step inside repeated steps" - {
      // Before ×2, then Outer ×3 of (First, Inner ×2 of (Second, Focus ×4 of (Child), Third), Fourth), then After
      val (before, outer, first, inner, second) = (step(Attack, 2), step(Strength, 3), step(Defence, 1), step(Ranged, 2), step(Prayer, 1))
      val (focus, child, third, fourth, after) = (step(Magic, 4), step(Cooking, 1), step(Fishing, 1), step(Mining, 1), step(Smithing, 1))
      val plan = forest(
        List(before, outer, after),
        outer -> List(first, inner, fourth),
        inner -> List(second, focus, third),
        focus -> List(child)
      )
      val beforeFocus = Map(Attack -> 2, Strength -> 1, Defence -> 1, Ranged -> 1, Prayer -> 1)

      "shows the first time it's reached, before it and after its own effects" in
        project(plan, Some(focus)).map { projection =>
          played(projection.playerBeforeStep) shouldBe beforeFocus
          played(projection.playerAfterEffects) shouldBe beforeFocus + (Magic -> 1)
          projection.focusID shouldBe Some(focus.id)
        }

      "shows the end of the last time it's played, with what comes between" in
        project(plan, Some(focus)).map(projection =>
          played(projection.playerAfterAllReps) shouldBe Map(
            Attack -> 2,
            Strength -> 3,
            Defence -> 3,
            Ranged -> 6,
            Prayer -> 6,
            Magic -> 24,
            Cooking -> 24,
            // Not after the last time
            Fishing -> 5,
            Mining -> 2
          )
        )
    }

    "for a step inside one that repeats until a condition is met" - {
      def untilAttack(times: Int): Repetitions =
        Repetitions.Until(StopCondition.SkillReaches(Attack, ExpTarget.AtExp(Exp(times)), stopBefore = false), max = None)

      "stops where the repeated step would have started, if it doesn't run the last time" in {
        // Trip ×3 of (Prepare, Repeated until 2 of (Focus, Rest), Tidy)
        val (trip, prepare, repeated, tidy) = (step(Strength, 3), step(Defence, 1), step(Ranged, untilAttack(2)), step(Mining, 1))
        val (focus, rest) = (step(Attack, 1), step(Magic, 1))
        val plan = forest(List(trip), trip -> List(prepare, repeated, tidy), repeated -> List(focus, rest))
        project(plan, Some(focus)).map(projection =>
          played(projection.playerAfterAllReps) shouldBe
            Map(Strength -> 3, Defence -> 3, Ranged -> 2, Attack -> 2, Magic -> 2, Mining -> 2)
        )
      }

      "stops there for a step further in too" in {
        // Trip ×3 of (Repeated until 4 of (Inner ×2 of (Focus)))
        val (trip, repeated, inner, focus) = (step(Strength, 3), step(Ranged, untilAttack(4)), step(Magic, 2), step(Attack, 1))
        val plan = forest(List(trip), trip -> List(repeated), repeated -> List(inner), inner -> List(focus))
        project(plan, Some(focus)).map(projection =>
          played(projection.playerAfterAllReps) shouldBe Map(Strength -> 3, Ranged -> 2, Magic -> 4, Attack -> 4)
        )
      }

      "plays its last repetition if it does run the last time" in {
        // Trip ×3 of (Repeated until 5, at most 2 times, of (Focus, Rest))
        val limited = Repetitions.Until(StopCondition.SkillReaches(Attack, ExpTarget.AtExp(Exp(5)), stopBefore = false), max = Some(2))
        val (trip, repeated, focus, rest) = (step(Strength, 3), step(Ranged, limited), step(Attack, 1), step(Magic, 1))
        val plan = forest(List(trip), trip -> List(repeated), repeated -> List(focus, rest))
        project(plan, Some(focus)).map(projection =>
          played(projection.playerAfterAllReps) shouldBe Map(Strength -> 3, Ranged -> 5, Attack -> 5, Magic -> 4)
        )
      }

      "plays it once if it never runs, so that the view still shows where it would be" in {
        val (before, trip, repeated, focus) = (step(Attack, 2), step(Strength, 3), step(Ranged, untilAttack(2)), step(Magic, 1))
        val plan = forest(List(before, trip), trip -> List(repeated), repeated -> List(focus))
        project(plan, Some(focus)).map(projection =>
          played(projection.playerAfterAllReps) shouldBe Map(Attack -> 2, Strength -> 3, Ranged -> 1, Magic -> 1)
        )
      }
    }

    "shows the end of the plan when nothing's focused" in {
      val (first, second) = (step(Attack, 2), step(Strength, 3))
      project(forest(List(first, second)), focus = None).map { projection =>
        val end = Map(Attack -> 2, Strength -> 3)
        List(projection.playerBeforeStep, projection.playerAfterEffects, projection.playerAfterAllReps).map(played) shouldBe List(end, end, end)
        projection.focusID shouldBe None
      }
    }

    "counts the time taken by earlier steps for a step that repeats until the plan reaches a time" in {
      val until = Repetitions.Until(
        StopCondition.TimeElapsed(StopCondition.TimeOrigin.PlanStart, Duration.seconds(600), stopBefore = false),
        max = None
      )
      val minute = Duration.seconds(60)
      val earlier = step(Attack, 7).deepCopy(duration = minute)
      val repeated = step(Strength, until).deepCopy(duration = minute)
      project(forest(List(earlier, repeated)), Some(repeated)).map(projection =>
        played(projection.playerAfterAllReps) shouldBe Map(Attack -> 7, Strength -> 3)
      )
    }
  }
}
