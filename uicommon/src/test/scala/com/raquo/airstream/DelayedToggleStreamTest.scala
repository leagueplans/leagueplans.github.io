package com.raquo.airstream

import com.leagueplans.uicommon.utils.airstream.ObservableOps.withDelayedToggling
import com.raquo.airstream.DelayedToggleStream.Action
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.duration.{Duration, DurationInt}
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js.timers.setTimeout

final class DelayedToggleStreamTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val open = Action.Open("tooltip", 5.milliseconds)
  private val close = Action.Close("tooltip", 5.milliseconds)
  private val openAnother = Action.Open("another", 5.milliseconds)

  /** @param atOnce what's let through before any time passes
    * @param later what has been let through once every delay has passed
    */
  private def test(actions: Action[String]*)(atOnce: Action[String]*)(later: Action[String]*): Future[Assertion] = {
    val owner = ManualOwner()
    val bus = EventBus[Action[String]]()
    val values = mutable.ListBuffer.empty[Action[String]]
    bus.events.withDelayedToggling(identity).foreach(values += _)(using owner)
    actions.foreach(bus.emit)
    values.toList shouldBe atOnce.toList

    val waited = Promise[Unit]()
    setTimeout(50)(waited.success(()))
    waited.future.map { _ =>
      owner.killSubscriptions()
      values.toList shouldBe later.toList
    }
  }

  "DelayedToggleStream" - {
    "opens and closes after their delays" in {
      test(open)()(open).flatMap(_ => test(close)()(close))
    }

    "cancels opening something that closes in the meantime, and closing something that opens" in {
      test(open, close)()().flatMap(_ => test(close, open)()())
    }

    "opens once if it's asked to again in the meantime" in test(open, open)()(open)

    "keeps different things apart" in test(open, openAnother, close)()(openAnother)

    "acts at once without a delay" in {
      val now = Action.Open("tooltip", Duration.Zero)
      test(now)(now)(now)
    }

    "drops everything that's waiting when it's told to abort" in
      test(open, openAnother, Action.AbortAll)(Action.AbortAll)(Action.AbortAll)
  }
}
