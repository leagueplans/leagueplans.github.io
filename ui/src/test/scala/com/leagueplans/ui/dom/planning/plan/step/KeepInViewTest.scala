package com.leagueplans.ui.dom.planning.plan.step

import com.leagueplans.ui.dom.planning.plan.step.KeepInView.{Progress, giveUpAfter, settledAfter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.{DurationInt, FiniteDuration}

final class KeepInViewTest extends AnyFreeSpec with Matchers {
  private val start = 5.seconds

  /** How long is spent checking, with a frame every 10 ms, if the step is in view at the times `inView` gives */
  private def timeSpent(inView: FiniteDuration => Boolean): FiniteDuration =
    Iterator
      .iterate((0.millis, Option(Progress(startedAt = start, inViewSince = None)))) { (elapsed, progress) =>
        (elapsed + 10.millis, progress.flatMap(_.next(inView(elapsed), start + elapsed)))
      }
      .takeWhile((_, progress) => progress.nonEmpty)
      .map((elapsed, _) => elapsed)
      .toList
      .last

  "KeepInView" - {
    "how long to keep checking" - {
      "stops once the step has stayed in view" in {
        timeSpent(_ => true) shouldBe settledAfter
      }

      "starts counting again when the step is pushed out of view" in {
        timeSpent(_ != 100.millis) shouldBe settledAfter + 110.millis
      }

      "gives up on a step that can't be brought into view" in {
        timeSpent(_ => false) shouldBe giveUpAfter
      }
    }
  }
}
