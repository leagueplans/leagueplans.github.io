package com.leagueplans.ui.storage.worker

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.common.forest.{Forest, ForestResolver}
import com.leagueplans.ui.model.plan.{Plan, Step}
import com.leagueplans.ui.model.player.mode.Armageddon
import com.leagueplans.ui.storage.model.{LamportTimestamp, PlanID, PlanMetadata, StepUpdates}
import com.leagueplans.ui.storage.worker.StorageProtocol.{ToClient, ToCoordinator}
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
  private final class Browser(scope: WorkerScope) {
    private val coordinator = StorageCoordinator(PlanSubscriptions(FreeLocks), PlanStorage(scope))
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
    "replies when the browser refuses access to its storage" in {
      val scope = FakeFileSystem().open((operation, _) =>
        if (operation == "getDirectory") Outcome.Fail("SecurityError") else Outcome.Succeed
      )
      Browser(scope).ask(Tab(), ToCoordinator.ListPlans(1)).map(
        _ should matchPattern { case List(ToClient.ListPlansFailed(1, _)) => }
      )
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
  }
}
