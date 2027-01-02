package com.leagueplans.ui.dom.plans

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.planformat.{PlanMetadata, SchemaVersion}
import com.leagueplans.ui.dom.plans.PlanManager.{Notice, State}
import com.leagueplans.ui.dom.plans.form.NewPlan
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.storage.client.StorageClient
import com.leagueplans.ui.storage.model.errors.{DeletionError, FileSystemError}
import com.leagueplans.ui.storage.model.*
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator}
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.wrappers.locks.Locks
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.Date

final class PlanManagerTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val older = PlanID.fromString("older")
  private val newer = PlanID.fromString("newer")
  private val plans = Map(
    older -> PlanMetadata("Older", new Date(1000), SchemaVersion.values.last),
    newer -> PlanMetadata("Newer", new Date(2000), SchemaVersion.values.last)
  )

  private val third = PlanID.fromString("third")
  private val failure = FileSystemError.Damaged("settings.bin: No data")

  private def plan(name: String): Plan =
    NewPlan.emptyPlan(name, MainGame)

  private def exported(name: String): PlanExport =
    PlanExport(
      Encoder.encode(PlanMetadata(name)),
      Encoder.encode(plan(name).settings),
      Encoder.encode(StepMappings(Map.empty, List.empty)),
      Map.empty
    )

  /** Stands in for the worker that reads and saves plans, and only answers when told to */
  private final class FakeCoordinator extends MessagePortClient[ToCoordinator, ToClient] {
    val sent = mutable.ListBuffer.empty[ToCoordinator]
    private var handler: ToClient => ? = _ => ()

    def setMessageHandler(onMessage: ToClient => ?, onUndecodable: (ParsingFailure | DecodingFailure) => ?): Unit =
      handler = onMessage
    def send(message: ToCoordinator): Unit = sent += message
    def close(): Unit = ()
    def reply(message: ToClient): Unit = handler(message): Unit
  }

  /** Locks that nobody else ever holds */
  private object FreeLocks extends Locks {
    private def held = Locks.Held(() => (), js.Promise.resolve[Unit](()))
    def steal(name: String, onLost: () => Unit): js.Promise[Locks.Held] = js.Promise.resolve[Locks.Held](held)
    def ifAvailable(name: String): js.Promise[Option[Locks.Held]] = js.Promise.resolve[Option[Locks.Held]](Some(held))
    def whenReleased(name: String): js.Promise[Unit] = js.Promise.resolve[Unit](())
  }

  /** Waits for something that follows from taking or releasing a lock, which is never immediate */
  private def until(condition: => Boolean, attempts: Int = 50): Future[Unit] =
    if (condition) Future.unit
    else if (attempts == 0) Future.failed(new AssertionError("Waited too long"))
    else Future.unit.flatMap(_ => until(condition, attempts - 1))

  private final class Tab {
    private val coordinator = FakeCoordinator()
    private val answered = mutable.Set.empty[ToCoordinator]
    val owner = new ManualOwner
    val manager: PlanManager =
      PlanManager(new StorageClient(coordinator), ToastHub.Publisher(EventBus[ToastHub.Toast]().writer), FreeLocks)

    export coordinator.reply
    def sent: List[ToCoordinator] = coordinator.sent.toList
    def state: State = manager.state.now()

    /** Answers the latest request of a kind, which mustn't have been answered yet */
    def answer(f: PartialFunction[ToCoordinator, ToClient]): Unit = {
      val request = sent.findLast(f.isDefinedAt).getOrElse(fail(s"Not asked for: $sent"))
      if (!answered.add(request)) fail(s"Already answered: $request")
      reply(f(request))
    }

    def start(plans: Map[PlanID, PlanMetadata], unreadable: Set[PlanID] = Set.empty): Unit = {
      manager.start()
      answer { case ToCoordinator.ListPlans(id) => ToClient.Plans(id, PlanList(plans, unreadable)) }
    }

    def finishOpening(): Unit =
      answer { case ToCoordinator.Subscribe(id, planID) =>
        ToClient.Subscription(id, planID, LamportTimestamp.initial, plan("A plan"))
      }

    def openPlan: Option[PlanID] =
      state match {
        case State.Open(_, subscription) => Some(subscription.planID)
        case _ => None
      }

    /** Changes the open plan, as the planning page does */
    def edit(): Unit =
      state match {
        case State.Open(_, subscription) =>
          subscription.updates.foreach(_ => ())(using owner)
          subscription.save(MainGame.settings)
        case other => fail(s"No plan is open: $other")
      }

    def finishSaving(): Unit =
      answer { case ToCoordinator.Update(planID, lamport, _) => ToClient.UpdateSucceeded(planID, lamport) }
  }

  private object Tab {
    def withOpen(planID: PlanID, plans: Map[PlanID, PlanMetadata]): Tab = {
      val tab = Tab()
      tab.start(plans)
      tab.finishOpening()
      tab.openPlan shouldBe Some(planID)
      tab
    }
  }

  "PlanManager" - {
    "choosing the plan to open at startup" - {
      "picks the plan last open in this browser" in {
        PlanManager.choose(plans, lastOpen = Some(older)) shouldEqual Some(older)
      }

      "picks the most recently changed plan if none was open" in {
        PlanManager.choose(plans, lastOpen = None) shouldEqual Some(newer)
      }

      "picks the most recently changed plan if the last one no longer exists" in {
        PlanManager.choose(plans, lastOpen = Some(PlanID.fromString("deleted"))) shouldEqual Some(newer)
      }

      "picks nothing when there are no plans" in {
        PlanManager.choose(Map.empty, lastOpen = Some(older)) shouldEqual None
      }
    }

    "starting" - {
      "opens a plan" in {
        val tab = Tab()
        tab.start(plans)
        tab.state should matchPattern { case State.Opening(`newer`, "Newer", _) => }
        tab.finishOpening()
        tab.openPlan shouldBe Some(newer)
      }

      "welcomes a browser without plans" in {
        val tab = Tab()
        tab.start(Map.empty)
        tab.state shouldBe State.Welcome
      }

      "shows the plan picker when the only plans can't be read, so that they don't look lost" in {
        val tab = Tab()
        tab.start(Map.empty, unreadable = Set(older))
        tab.state shouldBe State.Picker(None)
      }

      "says so when the plans can't be listed" in {
        val tab = Tab()
        tab.manager.start()
        tab.answer { case ToCoordinator.ListPlans(id) => ToClient.ListPlansFailed(id, failure) }
        tab.state shouldBe State.Picker(Some(Notice.Problem("Couldn't read your plans", failure.message)))
        tab.manager.listFailed.now() shouldBe true
      }
    }

    "switching to another plan" - {
      "abandons a plan that's still being read, even if it arrives anyway" in {
        val tab = Tab()
        tab.start(plans)
        val first = tab.sent.collectFirst { case ToCoordinator.Subscribe(id, `newer`) => id }.get
        tab.manager.open(older)
        tab.sent should contain(ToCoordinator.CancelSubscribe(first))
        tab.reply(ToClient.Subscription(first, newer, LamportTimestamp.initial, plan("Newer")))
        tab.state should matchPattern { case State.Opening(`older`, _, _) => }
        tab.finishOpening()
        tab.openPlan shouldBe Some(older)
      }

      "waits for the open plan to save its changes" in {
        val tab = Tab.withOpen(newer, plans)
        tab.edit()
        tab.manager.hasUnsavedChanges.observe(using tab.owner).now() shouldBe true
        tab.manager.open(older)
        tab.openPlan shouldBe Some(newer)
        tab.manager.waitingForSaves.now() shouldBe Some(older)

        tab.finishSaving()
        tab.state should matchPattern { case State.Opening(`older`, _, _) => }
        tab.manager.waitingForSaves.now() shouldBe None
        tab.sent.collect { case ToCoordinator.Unsubscribe(_, id) => id } shouldBe List(newer)
      }

      "stops waiting if the open plan is picked again" in {
        val tab = Tab.withOpen(newer, plans)
        tab.edit()
        tab.manager.open(older)
        tab.manager.open(newer)
        tab.manager.waitingForSaves.now() shouldBe None
        tab.finishSaving()
        tab.openPlan shouldBe Some(newer)
      }

      "says so when the plan can't be opened" in {
        val tab = Tab.withOpen(newer, plans)
        tab.manager.open(older)
        tab.answer { case ToCoordinator.Subscribe(id, `older`) =>
          ToClient.SubscriptionFailed(id, older, errors.SubscriptionError.FileSystem(failure))
        }
        tab.state should matchPattern { case State.Picker(Some(Notice.Problem("Couldn't open “Older”", _))) => }
      }
    }

    "creating a plan" - {
      "opens it once it's saved" in {
        val tab = Tab.withOpen(newer, plans)
        tab.manager.create(PlanMetadata("Third"), plan("Third"))
        tab.openPlan shouldBe Some(newer)
        tab.answer { case ToCoordinator.Create(id, _, _) => ToClient.CreateSucceeded(id, third) }
        tab.finishOpening()
        tab.openPlan shouldBe Some(third)
      }

      "adds the first free number to a name that's taken" in {
        val tab = Tab.withOpen(newer, plans + (third -> PlanMetadata("Older (2)", new Date(1500), SchemaVersion.values.last)))
        tab.manager.create(PlanMetadata("Older"), plan("Older"))
        tab.sent.collect { case ToCoordinator.Create(_, metadata, plan) => (metadata.name, plan.name) } shouldBe
          List(("Older (3)", "Older (3)"))
      }
    }

    "deleting the open plan" - {
      def delete(tab: Tab): Unit = {
        tab.manager.deleteOpenPlan("Newer")
        tab.state shouldBe State.Picker(Some(Notice.Info("Deleting “Newer”…"))): Unit
      }

      "closes it first, then shows the other plans" in {
        val tab = Tab.withOpen(newer, plans)
        delete(tab)
        tab.sent.collect {
          case ToCoordinator.Unsubscribe(_, `newer`) => "close"
          case ToCoordinator.Delete(_, `newer`) => "delete"
        } shouldBe List("close", "delete")
        tab.answer { case ToCoordinator.Delete(id, _) => ToClient.DeleteSucceeded(id, newer) }
        tab.state shouldBe State.Picker(Some(Notice.Info("Deleted “Newer”.")))
      }

      "goes back to the welcome screen after the last plan" in {
        val tab = Tab.withOpen(newer, plans.removed(older))
        delete(tab)
        tab.answer { case ToCoordinator.Delete(id, _) => ToClient.DeleteSucceeded(id, newer) }
        tab.state shouldBe State.Welcome
      }

      "says so when it can't be deleted" in {
        val tab = Tab.withOpen(newer, plans)
        delete(tab)
        tab.answer { case ToCoordinator.Delete(id, _) => ToClient.DeleteFailed(id, newer, DeletionError.FileSystem(failure)) }
        tab.state should matchPattern { case State.Picker(Some(Notice.Problem("Couldn't delete “Newer”", _))) => }
      }

      "doesn't let it be opened meanwhile, but lets another be" in {
        val tab = Tab.withOpen(newer, plans)
        delete(tab)
        tab.manager.open(newer)
        tab.state shouldBe State.Picker(Some(Notice.Info("Deleting “Newer”…")))
        tab.manager.open(older)
        tab.answer { case ToCoordinator.Delete(id, _) => ToClient.DeleteSucceeded(id, newer) }
        tab.state should matchPattern { case State.Opening(`older`, _, _) => }
      }
    }

    "opening a plan made by an older version" - {
      val outdated = plans.updated(older, PlanMetadata("Older", new Date(1000), SchemaVersion.V10))

      def deletions(tab: Tab): List[PlanID] =
        tab.sent.collect { case ToCoordinator.Delete(_, id) => id }

      def fetches(tab: Tab): Int =
        tab.sent.count { case _: ToCoordinator.Fetch => true; case _ => false }

      /** Reads the old plan, once the tab has it to itself */
      def fetched(tab: Tab): Future[Unit] =
        until(fetches(tab) > 0).map(_ =>
          tab.answer { case fetch: ToCoordinator.Fetch => ToClient.FetchSucceeded(fetch.requestID, older, exported("Older")) }
        )

      def saved(tab: Tab): Unit =
        tab.answer { case ToCoordinator.Create(id, _, _) => ToClient.CreateSucceeded(id, third) }

      "saves it again as a new plan, and only then deletes the old one" in {
        val tab = Tab.withOpen(newer, outdated)
        tab.manager.open(older)
        tab.state shouldBe State.Updating(older, "Older")
        for {
          _ <- fetched(tab)
          _ = deletions(tab) shouldBe List.empty
          _ = saved(tab)
          _ <- until(deletions(tab).nonEmpty)
        } yield {
          deletions(tab) shouldBe List(older)
          tab.finishOpening()
          tab.openPlan shouldBe Some(third)
        }
      }

      "keeps the old one if the new one can't be saved" in {
        val tab = Tab.withOpen(newer, outdated)
        tab.manager.open(older)
        for {
          _ <- fetched(tab)
          _ = tab.answer { case ToCoordinator.Create(id, _, _) => ToClient.CreateFailed(id, failure) }
          // A deletion would follow within a few turns
          _ <- until(deletions(tab).nonEmpty).failed
        } yield {
          deletions(tab) shouldBe List.empty
          tab.state should matchPattern { case State.Picker(Some(Notice.Problem("Couldn't update “Older”", _))) => }
        }
      }

      "carries on updating it if another plan is picked, without opening it" in {
        val tab = Tab.withOpen(newer, outdated)
        tab.manager.open(older)
        tab.manager.open(newer)
        for {
          _ <- fetched(tab)
          _ = saved(tab)
          _ <- until(deletions(tab).nonEmpty)
        } yield {
          deletions(tab) shouldBe List(older)
          tab.finishOpening()
          tab.openPlan shouldBe Some(newer)
        }
      }

      "updates it once, even if it's picked again meanwhile" in {
        val tab = Tab.withOpen(newer, outdated)
        tab.manager.open(older)
        tab.manager.open(newer)
        tab.manager.open(older)
        for {
          _ <- fetched(tab)
          _ = saved(tab)
          _ <- until(deletions(tab).nonEmpty)
        } yield {
          fetches(tab) shouldBe 1
          tab.finishOpening()
          tab.openPlan shouldBe Some(third)
        }
      }
    }
  }
}
