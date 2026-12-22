package com.leagueplans.ui.projection.worker

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Plan, Requirement, Step, StepDetails}
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.Level
import com.leagueplans.ui.model.player.{Cache, ViewerAccount}
import com.leagueplans.ui.projection.worker.ProjectionProtocol.{Inbound, Outbound}
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}

final class ProjectionWorkerTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private final class FakePort extends MessagePortClient[Outbound, Inbound] {
    val sent = mutable.ListBuffer.empty[Outbound]
    def setMessageHandler(onMessage: Inbound => ?, onUndecodable: (ParsingFailure | DecodingFailure) => ?): Unit = ()
    def send(message: Outbound): Unit = sent += message
    def close(): Unit = ()
  }

  private val step = Step("Fish")
  private val plan = Forest.from(Map(step.id -> step), Map.empty, List(step.id))
  private val settings = Plan.Settings.Deferred(MainGame)
  private val account = ViewerAccount(jagexAccount = false, authenticator = false)
  private val cache = Cache(Set.empty, Set.empty, Set.empty, Set.empty, Set.empty)

  /** A step with a problem, since the player starts at level 1 */
  private val edited = step.copy(details = StepDetails("Fish").copy(requirements = List(Requirement.SkillLevel(Skill.Fishing, Level(50)))))
  private val edit = Inbound.ForestUpdated(id = 1, List(Forest.Update.UpdateData(step.id, edited)))

  /** Lets the worker do its next `count` pieces of work */
  private def turns(count: Int): Future[Unit] =
    (0 until count).foldLeft(Future.unit)((previous, _) => previous.flatMap(_ => Future.unit))

  private def inTurn(counts: Seq[Int])(f: Int => Future[Assertion]): Future[Assertion] =
    counts.foldLeft(Future.successful(succeed))((previous, count) => previous.flatMap(_ => f(count)))

  "ProjectionWorker" - {
    "finds the problems with an edit, whatever it was doing when the edit arrived" in
      inTurn(0 to 60) { count =>
        val port = FakePort()
        val worker = new ProjectionWorker(cache, port)
        for {
          _ <- Future.successful(worker.handle(Inbound.Initialise(id = 0, plan, settings, account)))
          _ <- turns(count)
          _ = worker.handle(edit)
          _ <- turns(100)
        } yield withClue(s"after $count turns, having sent ${port.sent.map(_.getClass.getSimpleName)}:")(
          port.sent.collect { case Outbound.ErrorsComputed(1, errors, _, _, _) => errors.keySet } should contain (Set(step.id))
        )
      }

    "doesn't look for problems again when only the focus changes" in {
      val port = FakePort()
      val worker = new ProjectionWorker(cache, port)
      for {
        _ <- Future.successful(worker.handle(Inbound.Initialise(id = 0, plan, settings, account)))
        _ <- turns(100)
        _ = worker.handle(Inbound.FocusChanged(id = 1, Some(step.id)))
        _ <- turns(100)
      } yield {
        port.sent.collect { case Outbound.ErrorsComputed(id, _, _, _, _) => id }.toList shouldBe List(0)
        port.sent.collect { case Outbound.ErrorDetectionSkipped(id) => id }.toList shouldBe List(1)
      }
    }
  }
}
