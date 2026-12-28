package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import com.raquo.airstream.core.{Observer, Transaction}
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Using

final class PlanHistoryTest extends AnyFreeSpec with Matchers {
  private val parent = Step("parent")
  private val child = Step("child")

  "PlanHistory" - {
    "track" - {
      /** Tracks edits, giving the IDs of the steps that each one's change added */
      def track(operations: (Forester[Step.ID, Step], (=> Unit) => Unit) => Unit): List[Option[Set[Step.ID]]] = {
        var tracked = List.empty[Option[Set[Step.ID]]]
        Using(new ManualOwner) { owner =>
          val history = PlanHistory(Forest.empty[Step.ID, Step], Observer.empty)
          history.forester.signal.foreach(_ => ())(using owner)
          operations(history.forester, edit =>
            history.track(edit)(change => tracked :+= change.map(_.after.nodes.keySet.toSet))
          )
        }(using _.killSubscriptions()).get
        tracked
      }

      "gives the change that the edit recorded" in {
        track { (forester, track) =>
          forester.add(parent)
          track(forester.add(child))
        } shouldEqual List(Some(Set(child.id)))
      }

      "gives nothing when the edit made no difference" in {
        track { (forester, track) =>
          forester.add(parent)
          track(forester.update(parent))
        } shouldEqual List(None)
      }

      "waits for an edit made several transactions deep" in {
        track((forester, track) =>
          Transaction(_ => track(Transaction(_ => Transaction(_ => forester.add(child)))))
        ) shouldEqual List(Some(Set(child.id)))
      }

      "ignores edits made before and after it in the same transaction" in {
        track((forester, track) =>
          Transaction { _ =>
            forester.add(parent)
            track(forester.update(parent))
            forester.add(child)
          }
        ) shouldEqual List(None)
      }
    }
  }
}
