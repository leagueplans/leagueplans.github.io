package com.leagueplans.ui.projection.calculation

import com.leagueplans.ui.model.common.forest.{Forest, ForestPropertyTest}
import com.leagueplans.ui.model.plan.{Repetitions, Step}
import com.leagueplans.ui.projection.calculation.loops.{LoopContext, Shortfalls}
import com.leagueplans.ui.projection.model.StepTiming
import com.leagueplans.uicommon.utils.scala.DurationOps.{safeAdd, safeMul}
import org.scalacheck.Gen
import org.scalacheck.rng.Seed
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.Duration
import scala.concurrent.{ExecutionContext, Future}

/** The worker times steps as it plays them. For steps that repeat a fixed number of times, that
  * must agree with working the timings out from the shape of the plan alone. */
final class StepTimingOracleTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val looping = new ForestFolder.Looping[Step, Unit] {
    def repetitions(step: Step): Repetitions = step.repetitions
    def duration(step: Step): Option[Duration] = step.duration.toOption.map(_.asScala)
    def context(acc: Unit, shortfalls: Shortfalls): LoopContext = throw IllegalStateException("No conditions")
    def shortfalls(acc: Unit, step: Step, reps: Int): Shortfalls = Shortfalls.none
  }

  private def timings(forest: Forest[Step.ID, Step]): Future[(Map[Step.ID, StepTiming], Duration)] =
    ForestFolder.foldLeftAsync(forest, (), new AbortController().signal, looping)((_, _, _) => ()).map { maybe =>
      val result = maybe.get
      (
        result.timings.map((id, timing) => id -> timing.copy(insideLoop = StepErrorFinder.insideLoop(forest, Map.empty, id))),
        result.elapsed.getOrElse(Duration.Zero)
      )
    }

  /** The first time a step is reached, and how long it takes. Neither has a value until the plan has
    * something in it that takes time. */
  private final case class Expected(start: Option[Duration], perRep: Option[Duration], perPass: Option[Duration], insideLoop: Boolean) {
    val finish: Option[Duration] = add(start, perPass)
  }

  private def add(a: Option[Duration], b: Option[Duration]): Option[Duration] =
    (a ++ b).reduceOption(_.safeAdd(_))

  private def expectedTimings(forest: Forest[Step.ID, Step]): (Map[Step.ID, Expected], Duration) = {
    def perRep(step: Step): Option[Duration] =
      forest.children(step.id).map(perPass).foldLeft(looping.duration(step))(add)
    def perPass(step: Step): Option[Duration] =
      perRep(step).map(_.safeMul(step.repetitions.assumed))

    /** Times steps that follow each other, giving when the last one finishes */
    def inTurn(steps: List[Step], start: Option[Duration], insideLoop: Boolean): (Map[Step.ID, Expected], Option[Duration]) =
      steps.foldLeft((Map.empty[Step.ID, Expected], start)) { case ((timed, previousFinish), step) =>
        // The plan's clock starts with the first step that takes time
        val expected = Expected(previousFinish.orElse(perPass(step).map(_ => Duration.Zero)), perRep(step), perPass(step), insideLoop)
        val (substeps, _) =
          inTurn(forest.children(step.id), add(expected.start, looping.duration(step)), insideLoop || step.repetitions.assumed > 1)
        (timed ++ substeps + (step.id -> expected), expected.finish)
      }

    val (timed, finish) = inTurn(forest.roots.flatMap(forest.get), start = None, insideLoop = false)
    (timed, finish.getOrElse(Duration.Zero))
  }

  private def check(forest: Forest[Step.ID, Step]): Future[Assertion] = {
    val (expectedByID, expectedEndTime) = expectedTimings(forest)
    timings(forest).map { (worked, endTime) =>
      withClue(s"$forest:") {
        endTime shouldEqual expectedEndTime
        worked.keySet shouldEqual forest.nodes.keySet
      }
      forest.nodes.keys.foreach { id =>
        val expected = expectedByID(id)
        val actual = worked(id)
        val ancestorReps = forest.ancestors(id).flatMap(forest.get).map(_.repetitions.assumed).product
        withClue(s"$id in $forest:") {
          actual.start shouldEqual expected.start
          actual.durationPerRep shouldEqual expected.perRep
          actual.firstPass shouldEqual expected.perPass
          actual.finish shouldEqual expected.finish
          actual.insideLoop shouldEqual expected.insideLoop
          actual.total shouldEqual expected.perPass.map(_.safeMul(ancestorReps))
          actual.totalReps shouldEqual forest.nodes(id).repetitions.assumed * ancestorReps
        }
      }
      succeed
    }
  }

  "Step timings" - {
    "agree with working them out from the shape of the plan" in {
      val samples = Gen.listOfN(200, ForestPropertyTest.opsGen).pureApply(Gen.Parameters.default, Seed(15102026))
      Future.traverse(samples)(ops => check(ForestPropertyTest.resolveAll(ops))).map(_ => succeed)
    }
  }
}
