package com.leagueplans.ui.projection.calculation.loops

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.plan.{ExpTarget, StopCondition}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.skill.Level
import com.leagueplans.ui.projection.model.{LoopPasses, LoopProblem, LoopRun}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class LoopMessagesTest extends AnyFreeSpec with Matchers {
  private val cache = Cache(Set.empty, Set.empty, Set.empty, Set.empty, Set.empty)

  private def reaches(skill: Skill, level: Int, stopBefore: Boolean = false): StopCondition =
    StopCondition.SkillReaches(skill, ExpTarget.AtLevel(Level(level)), stopBefore)

  private val fishing = reaches(Skill.Fishing, 50)
  private val cooking = reaches(Skill.Cooking, 40, stopBefore = true)
  private val both = StopCondition.And(cooking, fishing)

  private def run(outcome: LoopRun.Outcome, passedOn: Int*): LoopRun =
    LoopRun(reps = 1, outcome, passedOn.toList.map(LoopRun.Passed(_, List(cooking))))

  /** The passes of a step that's in a trip and a day. The day is on the same repetition throughout,
    * and the trip is on a new one for each pass. */
  private def summarise(repeating: String*)(runs: Iterable[LoopRun]): LoopPasses = {
    val tally =
      runs.zipWithIndex.foldLeft(LoopTally.empty[String]) { case (tally, (run, index)) =>
        tally.add(run, List("Day" -> 1, "Trip" -> (index + 1)))
      }
    LoopMessages.summarise(tally, both, "Fish", id => Option.when(repeating.contains(id))(id), cache)
  }

  private val met = LoopRun.Outcome.Met(List(both))
  private val stuck = "Running this step again doesn't bring this step closer to stopping"

  "LoopMessages" - {
    "gives the range of repetitions, and only the first few passes" in {
      val runs = List(5, 3, 9, 4, 1, 12, 7).map(LoopRun(_, met, List.empty))
      summarise("Trip")(runs) shouldBe
        LoopPasses(count = 7, fewest = 1, most = 12, alwaysMet = true, runs.take(4), problems = List.empty, hasMoreProblems = false)
    }

    "says where a problem happened by the steps around it that repeat, and counts the rest" in {
      summarise("Trip")(List.fill(8)(run(LoopRun.Outcome.NoProgress))).problems shouldBe List(
        LoopProblem(stuck, (1 to 5).toList.map(n => List("1st", "2nd", "3rd", "4th", "5th")(n - 1)).map(n => s"Trip ($n time)"), places = 8, List.empty)
      )
    }

    "names the step's own repetition along with where it was" in {
      summarise("Day", "Trip")(List(run(met), run(met, 2, 4))).problems shouldBe List(
        LoopProblem(
          "Cooking passes level 40 before this step stops",
          List("Day (1st time) › Trip (2nd time) › Fish (2nd time)", "Day (1st time) › Trip (2nd time) › Fish (4th time)"),
          places = 2,
          List(cooking)
        )
      )
    }

    "names the repetition in the message if nothing around the step repeats" in {
      summarise()(List(run(met, 2, 4))).problems shouldBe List(
        LoopProblem("Cooking passes level 40 the 2nd time this step runs", List.empty, places = 0, List(cooking)),
        LoopProblem("Cooking passes level 40 the 4th time this step runs", List.empty, places = 0, List(cooking))
      )
    }

    "gives problems in the order they first happened" in {
      val runs = List(run(met), run(LoopRun.Outcome.NoProgress), run(met, 3), run(LoopRun.Outcome.NoProgress))
      summarise("Trip")(runs).problems.map(problem => (problem.message, problem.places)) shouldBe
        List((stuck, 2), ("Cooking passes level 40 before this step stops", 1))
    }

    "limits how many different problems there are" - {
      "across passes, though it still counts where the first ones happened" in {
        // Each estimate makes a message of its own
        val estimates = (1 to 30) ++ List(1, 2, 1)
        val passes = summarise("Trip")(estimates.map(n => run(LoopRun.Outcome.TooSlow(200_000L + n))))
        passes.problems.size shouldBe LoopTally.issueLimit
        passes.problems.map(_.places).take(3) shouldBe List(3, 2, 1)
        passes.hasMoreProblems shouldBe true
      }

      "on one pass" in {
        val passes = summarise()(List(run(met, (1 to 30)*)))
        passes.problems.size shouldBe LoopTally.issueLimit
        passes.first.head.passedOn.size shouldBe LoopTally.issueLimit
        passes.hasMoreProblems shouldBe true
      }

      "but doesn't say there are more when there aren't" in {
        summarise()(List(run(met, (1 to 20)*))).hasMoreProblems shouldBe false
        summarise("Trip")(List(run(met, (1 to 30)*))).hasMoreProblems shouldBe false
      }
    }
  }
}
