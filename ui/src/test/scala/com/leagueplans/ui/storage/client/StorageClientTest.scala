package com.leagueplans.ui.storage.client

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Completion, Plan}
import com.leagueplans.ui.model.player.mode.Armageddon
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.storage.model.errors.{DeletionError, FileSystemError, SubscriptionError, UpdateError}
import com.leagueplans.ui.storage.model.{LamportTimestamp, LoadProgress, PlanID}
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator}
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.scalajs.js

final class StorageClientTest extends AnyFreeSpec with Matchers {
  private val planID = PlanID.fromString("plan")
  private val plan = Plan("Plan", Forest.empty, Armageddon.settings, Completion.none)

  private final class FakeCoordinator extends MessagePortClient[ToCoordinator, ToClient] {
    val sent = mutable.ListBuffer.empty[ToCoordinator]
    private var handler: ToClient => ? = _ => ()
    private var undecodableHandler: (ParsingFailure | DecodingFailure) => ? = _ => ()

    def setMessageHandler(
      onMessage: ToClient => ?,
      onUndecodable: (ParsingFailure | DecodingFailure) => ?
    ): Unit = {
      handler = onMessage
      undecodableHandler = onUndecodable
    }
    def send(message: ToCoordinator): Unit = sent += message
    def close(): Unit = ()

    def reply(message: ToClient): Unit = handler(message): Unit
    def replyUndecodably(): Unit = undecodableHandler(DecodingFailure("Unexpected field")): Unit

    def subscribeIDs: List[Long] =
      sent.toList.collect { case ToCoordinator.Subscribe(id, _) => id }
  }

  private def test(f: (StorageClient, FakeCoordinator) => Any): Unit = {
    val coordinator = FakeCoordinator()
    f(new StorageClient(coordinator), coordinator): Unit
  }

  /** What's written to the console as errors while `f` runs */
  private def errorsLoggedBy(f: => Unit): List[String] = {
    val console = js.Dynamic.global.console
    val original = console.error
    val logged = mutable.ListBuffer.empty[String]
    val record: js.Function1[js.Any, Unit] = message => logged += message.toString: Unit
    console.error = record
    try f
    finally console.error = original
    logged.toList
  }

  "StorageClient" - {
    "says when plans are being created or deleted, and only then" in test { (client, coordinator) =>
      val owner = new ManualOwner
      val isChanging = client.isChangingPlans.observe(using owner)
      client.refreshPlans()
      client.fetch(planID, includeDamaged = false)
      isChanging.now() shouldBe false

      client.create(PlanMetadata("Plan"), plan)
      client.delete(planID)
      isChanging.now() shouldBe true
      coordinator.sent.toList.foreach {
        case ToCoordinator.Create(id, _, _) => coordinator.reply(ToClient.CreateSucceeded(id, planID))
        case _ => ()
      }
      isChanging.now() shouldBe true
      coordinator.sent.toList.foreach {
        case ToCoordinator.Delete(id, _) =>
          coordinator.reply(ToClient.DeleteFailed(id, planID, DeletionError.PlanOpenInAnotherWindow))
        case _ => ()
      }
      isChanging.now() shouldBe false
      owner.killSubscriptions()
    }

    "records each failure in the page's console, with what was being done, the plan, and the detail" in test { (client, coordinator) =>
      val error = FileSystemError.Damaged("settings.bin: No data")
      client.delete(planID)
      client.create(PlanMetadata(plan.name), plan)
      client.refreshPlans()
      client.subscribe(planID)
      val requests = coordinator.sent.toList

      errorsLoggedBy {
        requests.foreach {
          case ToCoordinator.Delete(id, _) => coordinator.reply(ToClient.DeleteFailed(id, planID, DeletionError.FileSystem(error)))
          case ToCoordinator.Create(id, _, _) => coordinator.reply(ToClient.CreateFailed(id, error))
          case ToCoordinator.Subscribe(id, _) => coordinator.reply(ToClient.SubscriptionFailed(id, planID, SubscriptionError.FileSystem(error)))
          case _ => ()
        }
        requests.collectFirst { case ToCoordinator.ListPlans(id) => id }.foreach(id => coordinator.reply(ToClient.ListPlansFailed(id, error)))
        coordinator.reply(ToClient.FetchFailed(requestID = 0, planID, error))
        coordinator.reply(ToClient.UpdateFailed(planID, LamportTimestamp.initial, UpdateError.FileSystem(error)))
      } should contain theSameElementsAs List(
        "Couldn't read all of plan [plan]: settings.bin: No data",
        "Couldn't delete plan [plan]: settings.bin: No data",
        "Couldn't save a new plan: settings.bin: No data",
        "Couldn't list plans: settings.bin: No data",
        "Couldn't open plan [plan]: settings.bin: No data",
        "Couldn't save a change to plan [plan]: settings.bin: No data"
      )
    }

    "once the coordinator has stopped" - {
      val reason = FileSystemError.Unexpected("The storage worker stopped")
      def quietly(f: => Unit): Unit = errorsLoggedBy(f): Unit

      "fails everything that's waiting" in test { (client, _) =>
        val list = client.refreshPlans()
        val create = client.create(PlanMetadata(plan.name), plan)
        val subscribe = client.subscribe(planID)
        quietly(client.lose(reason))
        list.now() shouldBe Some(Left(reason))
        create.now() shouldBe Some(Left(reason))
        subscribe.result.now() shouldBe Some(Left(SubscriptionError.FileSystem(reason)))
      }

      "fails the open plan, so that the page can say so" in test { (client, coordinator) =>
        val owner = new ManualOwner
        val pending = client.subscribe(planID)
        coordinator.reply(ToClient.Subscription(coordinator.subscribeIDs.last, planID, LamportTimestamp.initial, plan))
        val subscription = pending.result.now().flatMap(_.toOption).map(_._2).get
        subscription.updates.foreach(_ => ())(using owner)
        val status = subscription.status.observe(using owner)
        quietly(client.lose(reason))
        status.now() shouldBe Status.Failed(reason.message)
      }
    }

    "subscribe" - {
      "reports progress as the coordinator sends it" in test { (client, coordinator) =>
        val owner = new ManualOwner
        val pending = client.subscribe(planID)
        val id = coordinator.subscribeIDs.head
        val progress = pending.progress.observe(using owner)
        progress.now() shouldBe None

        coordinator.reply(ToClient.SubscribeProgress(id, 0, 40))
        progress.now() shouldBe Some(LoadProgress(0, 40))

        coordinator.reply(ToClient.SubscribeProgress(id, 25, 40))
        progress.now() shouldBe Some(LoadProgress(25, 40))
        owner.killSubscriptions()
      }

      "cancelling resolves the result immediately and tells the coordinator" in test { (client, coordinator) =>
        val pending = client.subscribe(planID)
        val id = coordinator.subscribeIDs.head
        pending.result.now() shouldBe None

        pending.cancel()
        pending.result.now() shouldEqual Some(Left(SubscriptionError.Cancelled))
        coordinator.sent.toList.last shouldEqual ToCoordinator.CancelSubscribe(id)
      }

      "cancelling leaves the client idle without failing" in test { (client, coordinator) =>
        val owner = new ManualOwner
        val status = client.status.observe(using owner)
        val pending = client.subscribe(planID)
        val id = coordinator.subscribeIDs.head
        status.now() shouldEqual Status.Busy

        pending.cancel()
        status.now() shouldEqual Status.Idle

        coordinator.reply(ToClient.SubscriptionFailed(id, planID, SubscriptionError.Cancelled))
        status.now() shouldEqual Status.Idle
        owner.killSubscriptions()
      }

      "ignores progress after cancelling" in test { (client, coordinator) =>
        val pending = client.subscribe(planID)
        pending.cancel()
        coordinator.reply(ToClient.SubscribeProgress(coordinator.subscribeIDs.head, 1, 2))
        pending.progress.now() shouldBe None
      }

      "closes, and doesn't expose, a subscription that arrives after cancelling" in test { (client, coordinator) =>
        val pending = client.subscribe(planID)
        pending.cancel()
        val sentBefore = coordinator.sent.size

        coordinator.reply(ToClient.Subscription(coordinator.subscribeIDs.head, planID, LamportTimestamp.initial, plan))
        pending.result.now() shouldEqual Some(Left(SubscriptionError.Cancelled))
        coordinator.sent.drop(sentBefore).toList should matchPattern {
          case List(ToCoordinator.Unsubscribe(_, `planID`)) =>
        }
      }

      "keeps the plan subscribed if it's been asked for again since cancelling" in test { (client, coordinator) =>
        val cancelled = client.subscribe(planID)
        cancelled.cancel()
        val again = client.subscribe(planID)
        val sentBefore = coordinator.sent.size

        coordinator.reply(ToClient.Subscription(coordinator.subscribeIDs.head, planID, LamportTimestamp.initial, plan))
        coordinator.sent.drop(sentBefore) shouldBe empty

        coordinator.reply(ToClient.Subscription(coordinator.subscribeIDs.last, planID, LamportTimestamp.initial, plan))
        again.result.now() should matchPattern { case Some(Right((`plan`, _))) => }
      }

      "doesn't treat other requests as cancelled" in test { (client, coordinator) =>
        val cancelled = client.subscribe(planID)
        val kept = client.subscribe(planID)
        cancelled.cancel()

        coordinator.reply(ToClient.Subscription(coordinator.subscribeIDs.last, planID, LamportTimestamp.initial, plan))
        kept.result.now() should matchPattern { case Some(Right((`plan`, _))) => }
      }

      "ignores cancelling once the plan has arrived" in test { (client, coordinator) =>
        val pending = client.subscribe(planID)
        coordinator.reply(ToClient.Subscription(coordinator.subscribeIDs.head, planID, LamportTimestamp.initial, plan))
        val sentBefore = coordinator.sent.size

        pending.cancel()
        pending.result.now() should matchPattern { case Some(Right(_)) => }
        coordinator.sent.size shouldEqual sentBefore
      }

      "reports failures other than cancellation" in test { (client, coordinator) =>
        val owner = new ManualOwner
        val status = client.status.observe(using owner)
        val pending = client.subscribe(planID)
        val error = SubscriptionError.LockUnavailable("nope")

        coordinator.reply(ToClient.SubscriptionFailed(coordinator.subscribeIDs.head, planID, error))
        pending.result.now() shouldEqual Some(Left(error))
        status.now() shouldEqual Status.Failed(error.message)
        owner.killSubscriptions()
      }
    }

    "a message that can't be decoded" - {
      "fails every request still waiting, and gives back the plans being asked for" in test { (client, coordinator) =>
        val owner = new ManualOwner
        val status = client.status.observe(using owner)
        val pending = client.subscribe(planID)
        val refresh = client.refreshPlans()
        val id = coordinator.subscribeIDs.head
        val sentBefore = coordinator.sent.size

        coordinator.replyUndecodably()
        pending.result.now() should matchPattern { case Some(Left(SubscriptionError.FileSystem(_))) => }
        refresh.now() should matchPattern { case Some(Left(_)) => }
        status.now() should matchPattern { case Status.Failed(_) => }
        coordinator.sent.drop(sentBefore).toList should matchPattern {
          case List(ToCoordinator.CancelSubscribe(`id`), ToCoordinator.Unsubscribe(_, `planID`)) =>
        }
        owner.killSubscriptions()
      }

      "ignores the replies that arrive afterwards" in test { (client, coordinator) =>
        val pending = client.subscribe(planID)
        val id = coordinator.subscribeIDs.head
        coordinator.replyUndecodably()
        val failed = pending.result.now()
        val sentBefore = coordinator.sent.size

        coordinator.reply(ToClient.Subscription(id, planID, LamportTimestamp.initial, plan))
        pending.result.now() shouldEqual failed
        coordinator.sent.drop(sentBefore).toList should matchPattern {
          case List(ToCoordinator.Unsubscribe(_, `planID`)) =>
        }
      }
    }
  }
}
