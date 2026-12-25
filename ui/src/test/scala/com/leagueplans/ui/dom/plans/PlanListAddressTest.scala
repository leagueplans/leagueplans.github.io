package com.leagueplans.ui.dom.plans

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.planformat.{PlanMetadata, SchemaVersion}
import com.leagueplans.ui.dom.plans.PlanManager.State
import com.leagueplans.ui.storage.client.StorageClient
import com.leagueplans.ui.storage.model.{PlanID, PlanList}
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator}
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.eventbus.EventBus
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.scalajs.js.Date

final class PlanListAddressTest extends AnyFreeSpec with Matchers {
  /** Lists its plans when asked, and does nothing else */
  private final class FakeCoordinator(plans: PlanList) extends MessagePortClient[ToCoordinator, ToClient] {
    val sent = mutable.ListBuffer.empty[ToCoordinator]
    private var handler: ToClient => ? = _ => ()

    def setMessageHandler(onMessage: ToClient => ?, onUndecodable: (ParsingFailure | DecodingFailure) => ?): Unit =
      handler = onMessage

    def send(message: ToCoordinator): Unit = {
      sent += message
      message match {
        case ToCoordinator.ListPlans(id) => handler(ToClient.Plans(id, plans)): Unit
        case _ => ()
      }
    }

    def close(): Unit = ()
  }

  private val current = PlanID.fromString("current")
  private val old = PlanID.fromString("old")
  private val plans = Map(
    current -> PlanMetadata("Current", new Date(1000), SchemaVersion.values.last),
    // The most recent, so it's the one that would be opened, and updated first
    old -> PlanMetadata("Old", new Date(2000), SchemaVersion.values.head)
  )

  private def start(plans: PlanList, listOnly: Boolean): (PlanManager, FakeCoordinator) = {
    val coordinator = FakeCoordinator(plans)
    val manager = PlanManager(new StorageClient(coordinator), ToastHub.Publisher(EventBus[ToastHub.Toast]().writer))
    manager.start(listOnly)
    (manager, coordinator)
  }

  "PlanListAddress" - {
    "shows the plan picker without asking for any plan" in {
      val (manager, coordinator) = start(PlanList(plans, Set.empty), listOnly = true)
      manager.state.now() shouldEqual State.Picker(None)
      manager.plans.now() shouldEqual plans
      coordinator.sent.toList should matchPattern { case List(ToCoordinator.ListPlans(_)) => }
    }

    "only does so when asked" in {
      val (manager, _) = start(PlanList(plans, Set.empty), listOnly = false)
      manager.state.now() shouldEqual State.Updating(old, "Old")
    }

    "still welcomes a browser without plans" in {
      start(PlanList(Map.empty, Set.empty), listOnly = true)._1.state.now() shouldEqual State.Welcome
    }

    "lets a plan be opened from there" in {
      val (manager, _) = start(PlanList(plans, Set.empty), listOnly = true)
      manager.open(current)
      manager.state.now() should matchPattern { case State.Opening(`current`, "Current", _) => }
    }

    "is recognised with or without a value, and among others" in {
      List("?plans", "?plans=", "?plans=1", "?a=b&plans").filterNot(PlanListAddress.isIn) shouldEqual List.empty
      List("", "?", "?plan", "?a=plans").filter(PlanListAddress.isIn) shouldEqual List.empty
    }

    "is taken out of the address alone" in {
      PlanListAddress.removeFrom("?plans") shouldEqual ""
      PlanListAddress.removeFrom("?dev-page=picker&plans") shouldEqual "?dev-page=picker"
    }
  }
}
