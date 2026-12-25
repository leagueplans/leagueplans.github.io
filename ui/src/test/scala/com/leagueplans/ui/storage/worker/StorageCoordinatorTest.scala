package com.leagueplans.ui.storage.worker

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.common.forest.{Forest, ForestResolver}
import com.leagueplans.ui.model.plan.{Plan, Step}
import com.leagueplans.ui.model.player.mode.Armageddon
import com.leagueplans.ui.storage.model.errors.{FileSystemError, SubscriptionError, UpdateError}
import com.leagueplans.ui.storage.model.{LamportTimestamp, PlanID, Rename, StepUpdates}
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator, WireUpdate}
import com.leagueplans.uicommon.utils.airstream.ObservableOps.flatMapConcat
import com.leagueplans.uicommon.wrappers.locks.Locks
import com.leagueplans.uicommon.wrappers.opfs.FakeFileSystem
import com.leagueplans.uicommon.wrappers.opfs.FakeFileSystem.Outcome
import com.leagueplans.uicommon.wrappers.workers.{MessagePortClient, WorkerScope}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.{Assertion, Inspectors}
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.util.Random

final class StorageCoordinatorTest extends AsyncFreeSpec with Matchers with Inspectors {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  /** As when no other version of the app is open */
  private object FreeLocks extends Locks {
    private def held: Locks.Held =
      Locks.Held(() => (), js.Promise.resolve[Unit](()))
    def steal(name: String, onLost: () => Unit): js.Promise[Locks.Held] =
      js.Promise.resolve[Locks.Held](held)
    def ifAvailable(name: String): js.Promise[Option[Locks.Held]] =
      js.Promise.resolve[Option[Locks.Held]](Some(held))
    def whenReleased(name: String): js.Promise[Unit] =
      js.Promise.resolve[Unit](())
  }

  /** Counts the locks that are held, and can lose them to another version of the app */
  private final class TrackedLocks extends Locks {
    private val holders = mutable.Set.empty[() => Unit]
    var taken = 0

    def held: Int = holders.size
    def loseAll(): Unit = {
      val lost = holders.toList
      holders.clear()
      lost.foreach(_())
    }

    def steal(name: String, onLost: () => Unit): js.Promise[Locks.Held] = {
      taken += 1
      holders += onLost
      js.Promise.resolve[Locks.Held](Locks.Held(() => holders -= onLost, js.Promise.resolve[Unit](())))
    }
    def ifAvailable(name: String): js.Promise[Option[Locks.Held]] =
      FreeLocks.ifAvailable(name)
    def whenReleased(name: String): js.Promise[Unit] =
      FreeLocks.whenReleased(name)
  }

  private final class Tab extends MessagePortClient[ToClient, ToCoordinator] {
    val received = mutable.ListBuffer.empty[ToClient]

    def setMessageHandler(
      onMessage: ToCoordinator => ?,
      onUndecodable: (ParsingFailure | DecodingFailure) => ?
    ): Unit = ()
    def send(message: ToClient): Unit = received += message
    def close(): Unit = ()
  }

  /** A coordinator, connected up as it is in its worker */
  private final class Browser(scope: WorkerScope, locks: Locks = FreeLocks) {
    private val coordinator = StorageCoordinator(PlanSubscriptions(locks), PlanStorage(scope))
    private val requests = EventBus[(Tab, ToCoordinator)]()
    requests.events
      .flatMapConcat(coordinator.handle)
      .foreach(_.foreach((port, message) => port.send(message)))(using new ManualOwner)

    def post(tab: Tab, message: ToCoordinator): Unit =
      message match {
        case ToCoordinator.CancelSubscribe(requestID) =>
          coordinator.cancelSubscribe(tab, requestID)
        case _ =>
          coordinator.received(tab, message)
          requests.writer.onNext((tab, message))
      }

    /** Sends a message from a tab, and gives the replies once nothing more is happening */
    def ask(tab: Tab, message: ToCoordinator): Future[List[ToClient]] = {
      val before = tab.received.size
      post(tab, message)
      settle().map(_ => tab.received.toList.drop(before))
    }
  }

  /** Everything here happens in promises, which all finish before the next macrotask */
  private def settle(): Future[Unit] =
    Future.unit.flatMap(_ => Future.unit)

  private val parent = Step("parent")
  private val child = Step("child")
  private val added = Step("added")
  private val plan = Plan(
    "Plan",
    Forest.from(Map(parent.id -> parent, child.id -> child), Map(parent.id -> List(child.id)), List(parent.id)),
    Armageddon.settings
  )

  private def create(files: FakeFileSystem): Future[PlanID] =
    Browser(files.open()).ask(Tab(), ToCoordinator.Create(1, PlanMetadata(plan.name), plan)).map {
      case List(ToClient.CreateSucceeded(_, id)) => id
      case other => fail(s"The plan wasn't created: $other")
    }

  /** Reads the plan as if the browser had just been opened */
  private def read(files: FakeFileSystem, id: PlanID): Future[Plan] =
    Browser(files.open()).ask(Tab(), ToCoordinator.Subscribe(1, id)).map(_.last match {
      case ToClient.Subscription(_, _, _, plan) => plan
      case other => fail(s"The plan didn't open: $other")
    })

  /** How a change is turned down when the tab that sent it is out of step with the plan */
  private def refusal(planID: PlanID, lamport: LamportTimestamp): List[ToClient] =
    List(ToClient.UpdateFailed(planID, lamport, UpdateError.OutOfSync), ToClient.SubscriptionTerminated(planID))

  private def answers(message: ToCoordinator)(reply: ToClient): Boolean =
    (message, reply) match {
      case (ToCoordinator.ListPlans(id), ToClient.Plans(to, _)) => id == to
      case (ToCoordinator.ListPlans(id), ToClient.ListPlansFailed(to, _)) => id == to
      case (ToCoordinator.Fetch(id, _), ToClient.FetchSucceeded(to, _, _)) => id == to
      case (ToCoordinator.Fetch(id, _), ToClient.FetchFailed(to, _, _)) => id == to
      case (ToCoordinator.Subscribe(id, _), ToClient.Subscription(to, _, _, _)) => id == to
      case (ToCoordinator.Subscribe(id, _), ToClient.SubscriptionFailed(to, _, _)) => id == to
      case (ToCoordinator.Update(_, lamport, _), ToClient.UpdateSucceeded(_, to)) => lamport == to
      case (ToCoordinator.Update(_, lamport, _), ToClient.UpdateFailed(_, to, _)) => lamport == to
      case (ToCoordinator.Delete(id, _), ToClient.DeleteSucceeded(to, _)) => id == to
      case (ToCoordinator.Delete(id, _), ToClient.DeleteFailed(to, _, _)) => id == to
      case _ => false
    }

  "StorageCoordinator" - {
    "says so in plain words when the browser refuses access to its storage" in {
      val scope = FakeFileSystem().open((operation, _) =>
        if (operation == "getDirectory") Outcome.Fail("SecurityError") else Outcome.Succeed
      )
      val message = "This browser isn't letting the planner save plans. If this is a private window, try a normal one."
      val browser = Browser(scope)
      for {
        listed <- browser.ask(Tab(), ToCoordinator.ListPlans(1))
        created <- browser.ask(Tab(), ToCoordinator.Create(2, PlanMetadata(plan.name), plan))
      } yield {
        listed.collect { case ToClient.ListPlansFailed(1, error) => error.message } shouldBe List(message)
        created.collect { case ToClient.CreateFailed(2, error) => error.message } shouldBe List(message)
      }
    }

    "replies once to every request, whatever order they come in" in {
      val random = Random(1)

      def attempt(): Future[Assertion] = {
        val files = FakeFileSystem()
        create(files).flatMap { planID =>
          val browser = Browser(files.open())
          val tabs = Vector.fill(2)(Tab())
          val lamports = Array.fill(2)(LamportTimestamp.initial)

          val sent = (1L to 12L).toList.map { requestID =>
            val i = random.nextInt(2)
            val message = random.nextInt(9) match {
              case 0 => ToCoordinator.ListPlans(requestID)
              case 1 => ToCoordinator.Fetch(requestID, planID)
              case 2 | 3 => ToCoordinator.Subscribe(requestID, planID)
              case 4 => ToCoordinator.Unsubscribe(requestID, planID)
              case 5 => ToCoordinator.CancelSubscribe(requestID - 1)
              case 6 | 7 =>
                lamports(i) = lamports(i).increment
                ToCoordinator.Update(planID, lamports(i), StepUpdates(List(Update.UpdateData(child.id, child))))
              case _ => ToCoordinator.Delete(requestID, planID)
            }
            browser.post(tabs(i), message)
            (tabs(i), message)
          }

          settle().map(_ =>
            forEvery(sent.filter {
              case (_, _: (ToCoordinator.Unsubscribe | ToCoordinator.CancelSubscribe)) => false
              case _ => true
            })((tab, message) => tab.received.count(answers(message)) shouldBe 1)
          )
        }
      }

      (1 to 200).foldLeft(Future.successful(succeed))((previous, _) => previous.flatMap(_ => attempt()))
    }

    "keeps a plan whole when an update stops partway" - {
      val adding = List(
        Update.AddNode(added.id, added),
        Update.AddLink(added.id, child.id),
        Update.UpdateData(parent.id, parent.deepCopy(description = "changed")),
        Update.UpdateData(child.id, child.deepCopy(description = "changed"))
      )
      val removing = List(Update.RemoveLink(child.id, parent.id), Update.RemoveNode(child.id))

      /** Opens and updates the plan, with the given outcome for the nth thing done to a file. Whether
        * there was an nth thing. */
      def attempt(updates: List[Update[Step.ID, Step]], outcome: Outcome, n: Int): Future[Boolean] = {
        val files = FakeFileSystem()
        var operations = 0
        val scope = files.open { (_, _) =>
          operations += 1
          // Nothing more happens once the app has closed
          if (operations == n || (operations > n && outcome == Outcome.Crash)) outcome else Outcome.Succeed
        }
        val browser = Browser(scope)
        val tab = Tab()
        val before = plan.steps
        val after = ForestResolver.resolve(before, updates)

        for {
          planID <- create(files)
          _ <- browser.ask(tab, ToCoordinator.Subscribe(1, planID))
          update = ToCoordinator.Update(planID, LamportTimestamp.initial.increment, StepUpdates(updates))
          replies <- browser.ask(tab, update)
          saved <- read(files, planID)
        } yield withClue(s"$outcome at $n, answered with $replies: ") {
          if (outcome != Outcome.Crash)
            replies.count(answers(update)) shouldBe 1: Unit
          if (replies.exists { case _: ToClient.UpdateSucceeded => true; case _ => false })
            saved.steps shouldEqual after: Unit

          // Each step is saved on its own, so some can have changed without the others
          Set(before.toChildren, after.toChildren) should contain(saved.steps.toChildren): Unit
          forEvery(saved.steps.nodes.toList)((id, step) => List(before.get(id), after.get(id)).flatten should contain(step)): Unit
          operations >= n
        }
      }

      def attemptAll(updates: List[Update[Step.ID, Step]], outcome: Outcome, n: Int = 1): Future[Assertion] =
        attempt(updates, outcome, n).flatMap(reached =>
          if (reached) attemptAll(updates, outcome, n + 1)
          // Fewer would mean that the update wasn't reached
          else n should be > 30
        )

      List(
        "as the app closes" -> Outcome.Crash,
        "as storage is full" -> Outcome.Fail("QuotaExceededError"),
        "as a file is in use" -> Outcome.Fail("NoModificationAllowedError")
      ).foreach { (reason, outcome) =>
        reason in attemptAll(adding, outcome).flatMap(_ => attemptAll(removing, outcome))
      }
    }

    "when a tab closes" - {
      import com.leagueplans.ui.storage.model.errors.DeletionError

      "saves what it had sent, and stops counting its plan as open" in {
        val files = FakeFileSystem()
        val locks = TrackedLocks()
        val browser = Browser(files.open(), locks)
        val (closed, open) = (Tab(), Tab())
        val lamport = LamportTimestamp.initial.increment
        for {
          planID <- create(files)
          _ <- browser.ask(closed, ToCoordinator.Subscribe(1, planID))
          _ = browser.post(closed, ToCoordinator.Update(planID, lamport, Rename("Last change")))
          _ <- browser.ask(closed, ToCoordinator.Disconnect)
          saved <- read(files, planID)
          deleted <- browser.ask(open, ToCoordinator.Delete(2, planID))
        } yield {
          saved.name shouldEqual "Last change"
          locks.held shouldBe 0
          deleted shouldEqual List(ToClient.DeleteSucceeded(2, planID))
        }
      }

      "leaves its plan open in the other tabs that have it" in {
        val files = FakeFileSystem()
        val locks = TrackedLocks()
        val browser = Browser(files.open(), locks)
        val (closed, open) = (Tab(), Tab())
        for {
          planID <- create(files)
          _ <- browser.ask(closed, ToCoordinator.Subscribe(1, planID))
          _ <- browser.ask(open, ToCoordinator.Subscribe(1, planID))
          _ <- browser.ask(closed, ToCoordinator.Disconnect)
          _ = locks.held shouldBe 1
          _ = closed.received.clear()
          lamport = LamportTimestamp.initial.increment
          saved <- browser.ask(open, ToCoordinator.Update(planID, lamport, Rename("Changed")))
          deleted <- browser.ask(Tab(), ToCoordinator.Delete(2, planID))
        } yield {
          saved shouldEqual List(ToClient.UpdateSucceeded(planID, lamport))
          closed.received shouldBe empty
          deleted shouldEqual List(ToClient.DeleteFailed(2, planID, DeletionError.PlanOpenInAnotherWindow))
        }
      }
    }

    "between tabs with the same plan open" - {
      def rename(name: String): StepUpdates | Plan.Settings | Rename = Rename(name)
      val first = LamportTimestamp.initial.increment
      val second = first.increment

      /** Opens the plan in each tab */
      def share(browser: Browser, planID: PlanID, tabs: Tab*): Future[Unit] =
        tabs.foldLeft(Future.unit)((previous, tab) =>
          previous.flatMap(_ => browser.ask(tab, ToCoordinator.Subscribe(1, planID))).map(
            _.last should matchPattern { case _: ToClient.Subscription => }: Unit
          )
        )

      def nameOf(files: FakeFileSystem, planID: PlanID): Future[String] =
        read(files, planID).map(_.name)

      "tells the others about each change, and the tab that made it that it's saved" in {
        val files = FakeFileSystem()
        val browser = Browser(files.open())
        val (here, elsewhere) = (Tab(), Tab())
        for {
          planID <- create(files)
          _ <- share(browser, planID, here, elsewhere)
          _ = elsewhere.received.clear()
          one <- browser.ask(here, ToCoordinator.Update(planID, first, rename("One")))
          two <- browser.ask(here, ToCoordinator.Update(planID, second, rename("Two")))
          saved <- nameOf(files, planID)
        } yield {
          (one ++ two) shouldEqual List(ToClient.UpdateSucceeded(planID, first), ToClient.UpdateSucceeded(planID, second))
          elsewhere.received.toList shouldEqual List(
            ToClient.Update(planID, first, WireUpdate(rename("One"))),
            ToClient.Update(planID, second, WireUpdate(rename("Two")))
          )
          saved shouldEqual "Two"
        }
      }

      "refuses a change from a tab that hasn't seen the latest one, and closes the plan there" in {
        val files = FakeFileSystem()
        val browser = Browser(files.open())
        val (here, elsewhere) = (Tab(), Tab())
        for {
          planID <- create(files)
          _ <- share(browser, planID, here, elsewhere)
          _ <- browser.ask(elsewhere, ToCoordinator.Update(planID, first, rename("Elsewhere")))
          late <- browser.ask(here, ToCoordinator.Update(planID, first, rename("Here")))
          // Even if it catches up, it's no longer subscribed
          after <- browser.ask(here, ToCoordinator.Update(planID, second, rename("Here")))
          saved <- nameOf(files, planID)
        } yield {
          late should contain theSameElementsAs refusal(planID, first)
          after should contain theSameElementsAs refusal(planID, second)
          saved shouldEqual "Elsewhere"
        }
      }

      "refuses a change from a tab that hasn't opened the plan" in {
        val files = FakeFileSystem()
        val browser = Browser(files.open())
        for {
          planID <- create(files)
          _ <- share(browser, planID, Tab())
          replies <- browser.ask(Tab(), ToCoordinator.Update(planID, first, rename("Here")))
          saved <- nameOf(files, planID)
        } yield {
          replies should contain theSameElementsAs refusal(planID, first)
          saved shouldEqual plan.name
        }
      }

      "closes the plan in every tab if a change can't be saved, as the files could be in any state" in {
        val files = FakeFileSystem()
        var full = false
        val browser = Browser(files.open((operation, _) =>
          if (full && operation == "write") Outcome.Fail("QuotaExceededError") else Outcome.Succeed
        ))
        val (here, elsewhere) = (Tab(), Tab())
        for {
          planID <- create(files)
          _ <- share(browser, planID, here, elsewhere)
          _ = elsewhere.received.clear()
          _ = full = true
          failed <- browser.ask(here, ToCoordinator.Update(planID, first, rename("One")))
          _ = full = false
          told = elsewhere.received.toList
          after <- browser.ask(elsewhere, ToCoordinator.Update(planID, first, rename("Two")))
        } yield {
          failed should contain theSameElementsAs List(
            ToClient.UpdateFailed(planID, first, UpdateError.FileSystem(FileSystemError.OutOfSpace)),
            ToClient.SubscriptionTerminated(planID)
          )
          told shouldEqual List(ToClient.SubscriptionTerminated(planID))
          after should contain theSameElementsAs refusal(planID, first)
        }
      }
    }

    "a plan's lock" - {
      "is let go if the plan can't be read" in {
        val files = FakeFileSystem()
        val locks = TrackedLocks()
        for {
          planID <- create(files)
          _ = files.damage(files.files.keys.find(_.endsWith(s"${child.id}.bin")).get)(_ => Array[Byte](1))
          replies <- Browser(files.open(), locks).ask(Tab(), ToCoordinator.Subscribe(1, planID))
        } yield {
          replies.last should matchPattern { case ToClient.SubscriptionFailed(_, _, _: SubscriptionError.FileSystem) => }
          locks.taken shouldBe 1
          locks.held shouldBe 0
        }
      }

      "is let go if the user stops waiting for the plan" in {
        val files = FakeFileSystem()
        val locks = TrackedLocks()
        var stuck = false
        val browser = Browser(files.open((_, _) => if (stuck) Outcome.Crash else Outcome.Succeed), locks)
        val tab = Tab()
        for {
          planID <- create(files)
          // The first request finds the folder, so that only reading the plan is held up
          _ <- browser.ask(tab, ToCoordinator.ListPlans(1))
          _ = stuck = true
          _ <- browser.ask(tab, ToCoordinator.Subscribe(2, planID))
          _ = locks.held shouldBe 1
          replies <- browser.ask(tab, ToCoordinator.CancelSubscribe(2))
        } yield {
          replies shouldEqual List(ToClient.SubscriptionFailed(2, planID, SubscriptionError.Cancelled))
          locks.held shouldBe 0
        }
      }

      "being taken by another version of the app while the plan is read closes the plan" in {
        val files = FakeFileSystem()
        val locks = TrackedLocks()
        val browser = Browser(
          files.open { (operation, name) =>
            if (operation == "getFile" && name == s"${child.id}.bin") locks.loseAll()
            Outcome.Succeed
          },
          locks
        )
        for {
          planID <- create(files)
          replies <- browser.ask(Tab(), ToCoordinator.Subscribe(1, planID))
        } yield replies.last shouldEqual ToClient.SubscriptionTakenOver(planID)
      }
    }
  }
}
