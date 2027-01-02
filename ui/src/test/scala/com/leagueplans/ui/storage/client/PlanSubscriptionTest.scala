package com.leagueplans.ui.storage.client

import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.storage.client.PlanSubscription.Message
import com.leagueplans.ui.storage.model.errors.{FileSystemError, UpdateError}
import com.leagueplans.ui.storage.model.{CompletionUpdate, LamportTimestamp, PlanID, Rename, StepUpdates}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

final class PlanSubscriptionTest extends AnyFreeSpec with Matchers {
  private val first = LamportTimestamp.initial.increment
  private val second = first.increment

  /** A subscription, with a stand-in for the coordinator
    *
    * @param listening whether the page is ready for changes from the start, rather than once it calls `listen`
    */
  private final class Subscribed(listening: Boolean = true) {
    private val owner = new ManualOwner
    private val messages = EventBus[Message]()
    val saved = mutable.ListBuffer.empty[(LamportTimestamp, StepUpdates | Plan.Settings | Rename | CompletionUpdate)]
    val received = mutable.ListBuffer.empty[StepUpdates | Plan.Settings | Rename | CompletionUpdate]
    var unsubscribed = 0

    val subscription: PlanSubscription =
      new PlanSubscription(
        PlanID.fromString("plan"),
        LamportTimestamp.initial,
        messages.events,
        (lamport, update) => saved += lamport -> update,
        () => unsubscribed += 1
      )
    def listen(): Unit = subscription.updates.foreach(received += _)(using owner): Unit
    if (listening) listen()
    private val statusNow = subscription.status.observe(using owner)

    def status: Status = statusNow.now()
    def reply(message: Message): Unit = messages.writer.onNext(message)
  }

  "PlanSubscription" - {
    "numbers each save after the last, so that the coordinator can tell if one is missed" in {
      val tab = Subscribed()
      tab.subscription.save(Rename("A"))
      tab.subscription.save(Rename("B"))
      tab.saved.toList shouldEqual List(first -> Rename("A"), second -> Rename("B"))
    }

    "is busy until every save has been confirmed" in {
      val tab = Subscribed()
      tab.status shouldBe Status.Idle

      tab.subscription.save(Rename("A"))
      tab.subscription.save(Rename("B"))
      tab.status shouldBe Status.Busy

      tab.reply(Message.UpdateSuccessful(first))
      tab.status shouldBe Status.Busy

      tab.reply(Message.UpdateSuccessful(second))
      tab.status shouldBe Status.Idle
    }

    "passes on changes made in other tabs, and numbers its own saves after them" in {
      val tab = Subscribed()
      tab.reply(Message.Update(first, Rename("Elsewhere")))
      tab.received.toList shouldEqual List(Rename("Elsewhere"))

      tab.subscription.save(Rename("Here"))
      tab.saved.toList shouldEqual List(second -> Rename("Here"))
    }

    "passes on changes made in other tabs before anything was listening" in {
      val tab = Subscribed(listening = false)
      tab.reply(Message.Update(first, Rename("A")))
      tab.reply(Message.Update(second, Rename("B")))

      tab.listen()
      tab.received.toList shouldEqual List(Rename("A"), Rename("B"))

      tab.reply(Message.Update(second.increment, Rename("C")))
      tab.received.toList shouldEqual List(Rename("A"), Rename("B"), Rename("C"))

      tab.subscription.save(Rename("Here"))
      tab.saved.toList shouldEqual List(second.increment.increment -> Rename("Here"))
    }

    "says so when another version of the app took the plan before anything was listening" in {
      val tab = Subscribed(listening = false)
      tab.reply(Message.TakenOver)
      tab.listen()
      tab.status shouldBe PlanSubscription.TakenOver
    }

    "can be closed before anything has listened" in {
      val tab = Subscribed(listening = false)
      tab.reply(Message.Update(first, Rename("Elsewhere")))
      tab.subscription.close()

      tab.listen()
      tab.received shouldBe empty
      tab.unsubscribed shouldBe 1
    }

    "stops if it's missed a change from another tab" in {
      val tab = Subscribed()
      tab.reply(Message.Update(second, Rename("Elsewhere")))

      tab.received shouldBe empty
      tab.status shouldEqual Status.Failed(UpdateError.OutOfSync.message)
      tab.unsubscribed shouldBe 1
    }

    "stops if another tab changed the plan before its own save arrived" in {
      val tab = Subscribed()
      tab.subscription.save(Rename("Here"))
      tab.reply(Message.Update(first, Rename("Elsewhere")))

      tab.received shouldBe empty
      tab.status shouldEqual Status.Failed(UpdateError.OutOfSync.message)
    }

    "stops for good once a save has failed" in {
      val tab = Subscribed()
      val reason = UpdateError.FileSystem(FileSystemError.InUse("settings.bin"))
      tab.subscription.save(Rename("A"))
      tab.reply(Message.UpdateFailed(first, reason))
      tab.status shouldEqual Status.Failed(reason.message)

      tab.subscription.save(Rename("B"))
      tab.reply(Message.Update(second, Rename("Elsewhere")))
      tab.saved.toList shouldEqual List(first -> Rename("A"))
      tab.received shouldBe empty
      tab.status shouldEqual Status.Failed(reason.message)
    }

    "says so when there's no space left for a change" in {
      val tab = Subscribed()
      tab.subscription.save(Rename("A"))
      tab.reply(Message.UpdateFailed(first, UpdateError.FileSystem(FileSystemError.OutOfSpace)))
      tab.status shouldBe PlanSubscription.OutOfSpace
      tab.unsubscribed shouldBe 1
    }

    "says so when another version of the app takes the plan" in {
      val tab = Subscribed()
      tab.reply(Message.TakenOver)
      tab.status shouldBe PlanSubscription.TakenOver
    }

    "saves nothing more once it's closed" in {
      val tab = Subscribed()
      tab.subscription.close()
      tab.subscription.save(Rename("A"))
      tab.saved shouldBe empty
      tab.unsubscribed shouldBe 1
    }
  }
}
