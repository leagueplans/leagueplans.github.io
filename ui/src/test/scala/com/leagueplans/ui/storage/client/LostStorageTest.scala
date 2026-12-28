package com.leagueplans.ui.storage.client

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.ui.dom.plans.form.NewPlan
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.storage.model.errors.FileSystemError
import com.leagueplans.ui.storage.model.{LamportTimestamp, PlanID, Rename}
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator}
import com.leagueplans.uicommon.wrappers.locks.Locks
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Promise}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

final class LostStorageTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private final class FakeCoordinator extends MessagePortClient[ToCoordinator, ToClient] {
    val sent = mutable.ListBuffer.empty[ToCoordinator]
    private var handler: ToClient => ? = _ => ()

    def setMessageHandler(onMessage: ToClient => ?, onUndecodable: (ParsingFailure | DecodingFailure) => ?): Unit =
      handler = onMessage
    def send(message: ToCoordinator): Unit = sent += message
    def close(): Unit = ()
    def reply(message: ToClient): Unit = handler(message): Unit
  }

  /** Locks that are all held until told otherwise */
  private final class HeldLocks extends Locks {
    private val released = Promise[Unit]()
    def release(): Unit = released.success(()): Unit
    def steal(name: String, onLost: () => Unit): js.Promise[Locks.Held] = throw UnsupportedOperationException()
    def ifAvailable(name: String): js.Promise[Option[Locks.Held]] = throw UnsupportedOperationException()
    def whenReleased(name: String): js.Promise[Unit] = released.future.toJSPromise
  }

  private val stopped = Some(Left(FileSystemError.Unexpected("The storage worker stopped")))

  "StorageClient" - {
    "notices that the coordinator has stopped by its lock, and then fails what's asked for at once" in {
      val (coordinator, locks) = (FakeCoordinator(), HeldLocks())
      val client = new StorageClient(coordinator, locks)
      val before = client.refreshPlans()
      client.isConnected shouldBe false
      coordinator.reply(ToClient.Connected("lock"))
      client.isConnected shouldBe true
      before.now() shouldBe None
      locks.release()
      for {
        _ <- js.Promise.resolve[Unit](()).toFuture
        _ = before.now() shouldBe stopped
        sent = coordinator.sent.size
        later = client.refreshPlans()
        _ = later.now() shouldBe None
        _ <- js.Promise.resolve[Unit](()).toFuture
      } yield {
        later.now() shouldBe stopped
        coordinator.sent.size shouldBe sent
      }
    }

    "tells a plan whose page wasn't there to hear it, once a change is made to it" in {
      val (coordinator, owner) = (FakeCoordinator(), new ManualOwner)
      val client = new StorageClient(coordinator, HeldLocks())
      val planID = PlanID.fromString("plan")
      val pending = client.subscribe(planID)
      coordinator.sent.collect { case ToCoordinator.Subscribe(id, _) => id }.foreach(id =>
        coordinator.reply(ToClient.Subscription(id, planID, LamportTimestamp.initial, NewPlan.emptyPlan("Plan", MainGame)))
      )
      client.lose(FileSystemError.Unexpected("The storage worker stopped"))
      val subscription = pending.result.now().flatMap(_.toOption).map(_._2).get
      subscription.updates.foreach(_ => ())(using owner)
      subscription.save(Rename("Changed"))
      js.Promise.resolve[Unit](()).toFuture.map { _ =>
        subscription.status.observe(using owner).now() shouldBe a[Status.Failed]
      }
    }
  }
}
