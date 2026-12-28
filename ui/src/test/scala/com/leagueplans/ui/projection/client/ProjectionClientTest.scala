package com.leagueplans.ui.projection.client

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Plan, Repetitions, Requirement, Step}
import com.leagueplans.ui.model.player.ViewerAccount
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.projection.model.{LoopPasses, LoopProblem, LoopRun, Projection, StepError, StepLoop, StepTiming}
import com.leagueplans.ui.projection.worker.ProjectionProtocol.{Inbound, Outbound}
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.{StrictSignal, Val, Var}
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.duration.{Duration, DurationInt}
import scala.util.Using

final class ProjectionClientTest extends AnyFreeSpec with Matchers {
  private final class FakePort extends MessagePortClient[Inbound, Outbound] {
    val sent = mutable.ListBuffer.empty[Inbound]
    private var handler: Outbound => ? = _ => ()

    def setMessageHandler(onMessage: Outbound => ?, onUndecodable: (ParsingFailure | DecodingFailure) => ?): Unit =
      handler = onMessage
    def send(message: Inbound): Unit = sent += message
    def close(): Unit = ()

    def receive(messages: Outbound*): Unit = messages.foreach(handler(_))
  }

  private val settings = Plan.Settings.Deferred(MainGame)
  private val step = Step("Fish")
  private val problem = StepError(StepError.Source.Requirement(0, Requirement.SkillLevel(Skill.Fishing, Level(50))), "Too low")
  private val foundProblems = ProjectionClient.ProblemsFound

  private def projection(xp: Int): Projection =
    Projection(settings.initialPlayer.copy(stats = Stats(Skill.Fishing -> Exp(xp))))

  private def errors(id: Long, errors: Map[Step.ID, List[StepError]] = Map.empty): Outbound =
    Outbound.ErrorsComputed(id, errors, Map.empty, Map.empty, Duration.Zero)

  /** What a client shows, watched as the page does */
  private final class Shown(client: ProjectionClient)(using ManualOwner) {
    private val projectionStatus = client.projectionsStatus.observe
    private val errorDetectionStatus = client.errorDetectionStatus.observe
    val projection: StrictSignal[Projection] = client.projection.observe
    val stepsWithErrors: StrictSignal[Map[Step.ID, List[StepError]]] = client.stepsWithErrors.observe

    def statuses: (Status, Status) = (projectionStatus.now(), errorDetectionStatus.now())
  }

  /** Starts with a client that has sent a plan to the worker, as message 0, and heard nothing back */
  private def test(f: (ProjectionClient, FakePort, Shown) => ManualOwner ?=> Assertion): Assertion = {
    val port = FakePort()
    val client = new ProjectionClient(
      port,
      Var(projection(0)).distinct,
      _stepsWithErrors = Var(Map.empty).distinct,
      _loops = Var(Map.empty).distinct,
      _timings = Var(Map.empty).distinct,
      _endTime = Var(Duration.Zero).distinct,
      Var(Status.Busy).distinct,
      Var(Status.Busy).distinct,
      lastSentID = 0L,
      lastReceivedProjectionID = None,
      lastReceivedErrorID = None,
      lastSettledErrorDetectionStatus = Status.Idle,
      failure = Val(None)
    )
    Using(new ManualOwner)(owner => f(client, port, Shown(client)(using owner))(using owner))(using _.killSubscriptions()).get
  }

  "ProjectionClient" - {
    "numbers each message it sends" in test { (client, port, _) =>
      client.changeFocus(Some(step.id))
      client.updateSettings(settings)
      client.updateAccount(ViewerAccount.default)
      client.applyForestUpdates(List.empty)
      client.initialise(Forest.empty, settings, ViewerAccount.default)
      port.sent.map(_.id).toList shouldBe List(1, 2, 3, 4, 5)
    }

    "stays busy until the worker has caught up with the latest change" in test { (client, port, shown) =>
      client.updateSettings(settings)
      port.receive(Outbound.Computed(0, projection(10)), errors(0))
      shown.statuses shouldBe (Status.Busy, Status.Busy)
      // What's been worked out so far is still shown
      shown.projection.now() shouldBe projection(10)

      port.receive(Outbound.Computed(1, projection(20)), errors(1))
      shown.statuses shouldBe (Status.Idle, Status.Idle)
      shown.projection.now() shouldBe projection(20)
    }

    "ignores an older answer that arrives after a newer one" in test { (client, port, shown) =>
      client.updateSettings(settings)
      port.receive(Outbound.Computed(1, projection(20)), errors(1, Map(step.id -> List(problem))))
      port.receive(Outbound.Computed(0, projection(10)), errors(0))
      shown.projection.now() shouldBe projection(20)
      shown.stepsWithErrors.now() shouldBe Map(step.id -> List(problem))
      shown.statuses shouldBe (Status.Idle, foundProblems)
    }

    "passes on everything that's worked out alongside the problems" in test { (client, port, _) =>
      val passes =
        LoopPasses(
          count = 2,
          fewest = 1,
          most = 3,
          alwaysMet = false,
          first = List(LoopRun(3, LoopRun.Outcome.NoProgress, List.empty), LoopRun(1, LoopRun.Outcome.TooSlow(9), List.empty)),
          problems = List(LoopProblem("Problem", List("Trip (1st time)"), places = 1, List.empty)),
          hasMoreProblems = true
        )
      val loops = Map(step.id -> StepLoop(Repetitions.once, passes))
      val timing = StepTiming(Some(1.minute), Some(2.minutes), Some(2.minutes), Some(2.minutes), totalReps = 1, insideLoop = false)
      port.receive(Outbound.ErrorsComputed(0, Map.empty, loops, Map(step.id -> timing), 3.minutes))
      client.loops.all.observe.now() shouldBe loops
      client.timings.get(step.id).observe.now() shouldBe timing
      client.timings.endTime.observe.now() shouldBe 3.minutes
    }

    "still says that there are problems after the focus changes, without looking for them again" in test { (client, port, shown) =>
      port.receive(Outbound.Computed(0, projection(0)), errors(0, Map(step.id -> List(problem))))
      client.changeFocus(Some(step.id))
      shown.statuses shouldBe (Status.Busy, foundProblems)
      port.receive(Outbound.Computed(1, projection(0)), Outbound.ErrorDetectionSkipped(1))
      shown.statuses shouldBe (Status.Idle, foundProblems)
    }

    "says what was found when the answer crosses with a change of focus" in test { (client, port, shown) =>
      port.receive(errors(0))
      client.updateSettings(settings)
      client.changeFocus(Some(step.id))
      // The worker sent this before it heard about the focus, so it won't look for problems again
      port.receive(errors(1, Map(step.id -> List(problem))), Outbound.ErrorDetectionSkipped(2))
      shown.statuses._2 shouldBe foundProblems
    }

    "says why the worker failed, unless there's been a change since" in test { (client, port, shown) =>
      client.updateSettings(settings)
      port.receive(Outbound.ComputeFailed(0, "old"), Outbound.ErrorDetectionFailed(0, "old"))
      shown.statuses shouldBe (Status.Busy, Status.Busy)
      port.receive(Outbound.ComputeFailed(1, "new"), Outbound.ErrorDetectionFailed(1, "new"))
      shown.statuses shouldBe (Status.Failed("new"), Status.Failed("new"))
    }
  }
}
