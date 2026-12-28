package com.leagueplans.ui.dom.plans

import com.leagueplans.ui.dom.plans.PlanUpdateLock.{Held, Outcome}
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.ui.storage.worker.PlanSubscriptions
import com.leagueplans.uicommon.wrappers.locks.Locks
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}

/** Uses the real lock manager, which Node has too */
final class PlanUpdateLockTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private def take(planID: PlanID): Future[Held] =
    PlanUpdateLock(Locks.web).take(planID).map {
      case Outcome.Taken(lock) => lock
      case Outcome.UpdatedElsewhere => fail("Another tab is updating the plan")
    }

  "PlanUpdateLock" - {
    "makes a second tab wait until the first has finished" in {
      val planID = PlanID.fromString("two-tabs")
      for {
        first <- take(planID)
        second = PlanUpdateLock(Locks.web).take(planID)
        _ <- first.releasePlan()
        waiting = second.isCompleted
        _ = first.release()
        outcome <- second
        // The first may not have finished, so the second can then update the plan itself
        again <- take(planID)
      } yield {
        again.release()
        waiting shouldBe false
        outcome shouldBe Outcome.UpdatedElsewhere
      }
    }

    "takes the plan from a tab running another version, and lets go of it to delete it" in {
      val planID = PlanID.fromString("older-tab")
      val plan = PlanSubscriptions.lockName(planID)
      var lost = false
      for {
        _ <- Locks.web.steal(plan, onLost = () => lost = true).toFuture
        update <- take(planID)
        whileUpdating <- Locks.web.ifAvailable(plan).toFuture
        _ <- update.releasePlan()
        afterwards <- Locks.web.ifAvailable(plan).toFuture
      } yield {
        afterwards.foreach(_.release())
        update.release()
        lost shouldBe true
        whileUpdating shouldBe None
        afterwards should not be None
      }
    }
  }
}
