package com.leagueplans.ui.projection.worker

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.common.model.{LeagueTask, LeagueTaskTier, Skill}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Effect, EffectList, ExpTarget, Plan, Repetitions, Requirement, Step, StepDetails, StopCondition}
import com.leagueplans.ui.model.player.mode.{LeaguesI, MainGame}
import com.leagueplans.ui.model.player.skill.{Exp, Level}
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
  private val task = LeagueTask(1, "Task", "Do a task", leagues1Props = Some(LeagueTaskTier.Easy))
  private val cache = Cache(Set.empty, Set.empty, Set.empty, Set(task), Set.empty)

  /** A step with a problem, since the player starts at level 1 */
  private val edited = step.copy(details = StepDetails("Fish").copy(requirements = List(Requirement.SkillLevel(Skill.Fishing, Level(50)))))
  private val edit = Inbound.ForestUpdated(id = 1, List(Forest.Update.UpdateData(step.id, edited)))

  /** Lets the worker do its next `count` pieces of work */
  private def turns(count: Int): Future[Unit] =
    (0 until count).foldLeft(Future.unit)((previous, _) => previous.flatMap(_ => Future.unit))

  /** What the worker sends in answer to each message, handled once it has finished with the last */
  private def replies(messages: Inbound*): Future[List[List[Outbound]]] =
    replies(cache, messages*)

  private def replies(cache: Cache, messages: Inbound*): Future[List[List[Outbound]]] = {
    val port = FakePort()
    val worker = new ProjectionWorker(cache, port)
    messages.foldLeft(Future.successful(List.empty[List[Outbound]]))((previous, message) =>
      for {
        earlier <- previous
        _ = port.sent.clear()
        _ = worker.handle(message)
        _ <- turns(100)
      } yield earlier :+ port.sent.toList
    )
  }

  private def initialise(step: Step): Inbound =
    Inbound.Initialise(id = 0, Forest.from(Map(step.id -> step), Map.empty, List(step.id)), settings, account)

  private def withEffects(effects: Effect*): Step =
    step.copy(details = StepDetails("Fish").copy(directEffects = EffectList(effects.toList)))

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

    "works everything out again when the settings change, for the same account" in {
      val changed = ViewerAccount(jagexAccount = true, authenticator = false)
      replies(
        initialise(withEffects(Effect.CompleteLeagueTask(task.id))),
        Inbound.AccountChanged(id = 1, changed),
        Inbound.SettingsChanged(id = 2, Plan.Settings.Deferred(LeaguesI))
      ).map { replies =>
        replies(1).collect { case Outbound.ErrorsComputed(1, errors, _, _, _) => errors.keySet } shouldBe List(Set(step.id))
        val afterwards = replies(2)
        afterwards.collect { case Outbound.Computed(2, projection) =>
          (projection.playerAfterAllReps.leagueStatus.leaguePoints, projection.playerAfterAllReps.bankSpace.unlocks)
        } shouldBe List((10, changed.bankUnlocks))
        // The task belongs to this league, but not to the main game
        afterwards.collect { case Outbound.ErrorsComputed(2, errors, _, _, _) => errors.keySet } shouldBe List(Set.empty)
      }
    }

    "works everything out again when the account changes, for the same settings" in {
      val changed = ViewerAccount(jagexAccount = true, authenticator = true)
      replies(initialise(step), Inbound.AccountChanged(id = 1, changed)).map { replies =>
        replies(1).collect { case Outbound.Computed(1, projection) => projection.playerAfterAllReps } shouldBe
          List(changed.applyTo(settings.initialPlayer))
        replies(1).collect { case Outbound.ErrorsComputed(id, _, _, _, _) => id } shouldBe List(1)
      }
    }

    "works out the players around the step that's focused" in {
      val fishing = withEffects(Effect.GainExp(Skill.Fishing, 1, Exp(50)))
      replies(initialise(fishing), Inbound.FocusChanged(id = 1, Some(step.id))).map(replies =>
        replies(1).collect { case Outbound.Computed(1, projection) =>
          (projection.focusID, projection.playerBeforeStep.stats(Skill.Fishing), projection.playerAfterEffects.stats(Skill.Fishing))
        } shouldBe List((Some(step.id), Exp(0), Exp(50)))
      )
    }

    "sends how a step that repeats until a condition is met played out" in {
      val until = Repetitions.Until(StopCondition.SkillReaches(Skill.Fishing, ExpTarget.AtLevel(Level(2)), stopBefore = false), max = None)
      // Level 2 is 83 xp
      val fishing = withEffects(Effect.GainExp(Skill.Fishing, 1, Exp(50))).deepCopy(repetitions = until)
      replies(initialise(fishing)).map(replies =>
        replies.head.collect { case Outbound.ErrorsComputed(0, _, loops, _, _) =>
          loops.view.mapValues(loop => (loop.repetitions, loop.passes.first.map(_.reps))).toMap
        } shouldBe List(Map(step.id -> (until, List(2))))
      )
    }

    "says so when it can't" - {
      // Looking anything up fails, which the real game data never does
      val broken = cache.copy(quests = Map.empty, leagueTasks = Map.empty)

      "work anything out, as it hasn't been given a plan" in {
        replies(Inbound.FocusChanged(id = 1, None)).map(_.head should matchPattern { case List(Outbound.ComputeFailed(1, _)) => })
      }

      "work out the player" in {
        // Working out the points needs the task
        replies(broken, initialise(withEffects(Effect.CompleteLeagueTask(task.id)))).map(
          _.head should matchPattern { case List(Outbound.ComputeFailed(0, _), Outbound.ErrorDetectionFailed(0, _)) => }
        )
      }

      "look for problems, and tries again after the next message" in {
        // The second completion is a problem, and its message names the quest
        val twice = withEffects(Effect.CompleteQuest(1), Effect.CompleteQuest(1))
        replies(broken, initialise(twice), Inbound.FocusChanged(id = 1, None)).map { replies =>
          replies.head should matchPattern { case List(Outbound.Computed(0, _), Outbound.ErrorDetectionFailed(0, _)) => }
          replies(1) should matchPattern { case List(Outbound.Computed(1, _), Outbound.ErrorDetectionFailed(1, _)) => }
        }
      }
    }
  }
}
