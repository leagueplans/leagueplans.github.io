package com.leagueplans.ui.dom.plans

import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.ui.storage.worker.PlanSubscriptions
import com.leagueplans.uicommon.wrappers.locks.Locks
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.thenable2future

/** Lets one tab at a time bring a plan up to date. The browser releases a tab's locks if it closes
  * partway, so another can then take over. */
final class PlanUpdateLock(locks: Locks) {
  import PlanUpdateLock.*

  /** Emits once this tab has the plan to itself, or once another tab that was updating it has
    * finished */
  def take(planID: PlanID): Future[Outcome] =
    locks.ifAvailable(s"leagueplans-update-$planID").flatMap {
      case Some(updating) =>
        takePlan(PlanSubscriptions.lockName(planID))
          .map(plan => Outcome.Taken(Held(updating, Some(plan))))
          .recover { case _ => Outcome.Taken(Held(updating, None)) }

      case None =>
        locks.whenReleased(s"leagueplans-update-$planID").map(_ => Outcome.UpdatedElsewhere)
    }

  /** A tab running an older version can have the plan open, and is told that it's been taken. It may
    * still be saving its last change, which the copy has to have. */
  private def takePlan(name: String): Future[Locks.Held] =
    locks.ifAvailable(name).flatMap {
      case Some(plan) =>
        Future.successful(plan)
      case None =>
        locks.steal(name, onLost = () => ()).flatMap { plan =>
          val settled = Promise[Locks.Held]()
          js.timers.setTimeout(lastSaveMillis)(settled.success(plan)): Unit
          settled.future
        }
    }
}

object PlanUpdateLock {
  private val lastSaveMillis = 500.0

  enum Outcome {
    case Taken(lock: Held)
    case UpdatedElsewhere
  }

  final class Held(updating: Locks.Held, plan: Option[Locks.Held]) {
    /** Lets go of the plan, so that it can be deleted, while other tabs still wait */
    def releasePlan(): Future[Unit] =
      plan.fold(Future.unit) { lock =>
        lock.release()
        lock.released
      }

    def release(): Unit = {
      plan.foreach(_.release())
      updating.release()
    }
  }
}
