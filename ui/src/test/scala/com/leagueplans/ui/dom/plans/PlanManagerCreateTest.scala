package com.leagueplans.ui.dom.plans

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.dom.plans.PlanManager.State
import com.leagueplans.ui.dom.plans.form.NewPlan
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.storage.client.StorageClient
import com.leagueplans.ui.storage.model.{PlanID, PlanList}
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator}
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.eventbus.EventBus
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

final class PlanManagerCreateTest extends AnyFreeSpec with Matchers {
  /** Stands in for the worker that saves plans, and only answers when told to */
  private final class FakeCoordinator extends MessagePortClient[ToCoordinator, ToClient] {
    val sent = mutable.ListBuffer.empty[ToCoordinator]
    private var handler: ToClient => ? = _ => ()

    def setMessageHandler(onMessage: ToClient => ?, onUndecodable: (ParsingFailure | DecodingFailure) => ?): Unit =
      handler = onMessage
    def send(message: ToCoordinator): Unit = sent += message
    def close(): Unit = ()
    def reply(message: ToClient): Unit = handler(message): Unit
  }

  "PlanManager" - {
    "creating a plan" - {
      val (existing, created) = (PlanID.fromString("existing"), PlanID.fromString("created"))
      val coordinatorAndManager = () => {
        val coordinator = FakeCoordinator()
        val manager = PlanManager(new StorageClient(coordinator), ToastHub.Publisher(EventBus[ToastHub.Toast]().writer))
        manager.refreshPlans()
        coordinator.sent.collect { case ToCoordinator.ListPlans(id) => id }.foreach(id =>
          coordinator.reply(ToClient.Plans(id, PlanList(Map(existing -> PlanMetadata("Existing")), Set.empty)))
        )
        (coordinator, manager)
      }
      def save(coordinator: FakeCoordinator): Unit =
        coordinator.sent.collectFirst { case ToCoordinator.Create(id, _, _) => id }.foreach(id =>
          coordinator.reply(ToClient.CreateSucceeded(id, created))
        )
      val plan = NewPlan.emptyPlan("New", MainGame)

      "opens it once it's saved" in {
        val (coordinator, manager) = coordinatorAndManager()
        manager.create(PlanMetadata("New"), plan)
        save(coordinator)
        manager.state.now() should matchPattern { case State.Opening(`created`, _, _) => }
      }

      "leaves another plan that's been picked meanwhile" in {
        val (coordinator, manager) = coordinatorAndManager()
        val result = manager.create(PlanMetadata("New"), plan)
        manager.open(existing)
        save(coordinator)
        result.now() shouldBe Some(Right(created))
        manager.state.now() should matchPattern { case State.Opening(`existing`, _, _) => }
      }

      "goes by when what led to it started, if that was earlier" in {
        val (coordinator, manager) = coordinatorAndManager()
        val movedOn = manager.movedOn()
        manager.open(existing)
        manager.create(PlanMetadata("New"), plan, movedOn)
        save(coordinator)
        manager.state.now() should matchPattern { case State.Opening(`existing`, _, _) => }
      }
    }
  }
}
