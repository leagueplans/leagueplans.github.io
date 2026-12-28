package com.leagueplans.ui.projection.client

import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

final class WorkerFailureTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  /** Why the worker is taken to have failed, after it gives an error if there's to be one */
  private def test(
    answer: => js.Promise[Int],
    givesError: Boolean = true,
    hasStarted: Boolean = false
  )(expected: Option[WorkerFailure]): Future[Assertion] = {
    val worker = new dom.EventTarget
    val failure = WorkerFailure.of(worker, () => answer).observe(using ManualOwner())
    if (hasStarted) worker.dispatchEvent(new dom.Event("message")): Unit
    if (givesError) worker.dispatchEvent(new dom.Event("error")): Unit
    // Long enough for the answer to be heard
    (0 until 10).foldLeft(Future.unit)((previous, _) => previous.flatMap(_ => Future.unit))
      .map(_ => failure.now() shouldBe expected)
  }

  "WorkerFailure" - {
    "says that the script has gone if the worker fails, and the site no longer has it" in
      test(js.Promise.resolve(404))(Some(WorkerFailure.ScriptMissing))

    "says that something couldn't be loaded" - {
      "if the worker failed before it started, though its script is there" in
        test(js.Promise.resolve(200))(Some(WorkerFailure.NotLoaded))

      "if the connection was lost" in
        test(js.Promise.reject("Failed to fetch"))(Some(WorkerFailure.NotLoaded))

      "if the site can't answer for now" in
        test(js.Promise.resolve(503))(Some(WorkerFailure.NotLoaded))
    }

    "says nothing" - {
      "about an error inside a worker that has started" in
        test(js.Promise.resolve(200), hasStarted = true)(None)

      "while the worker works, without asking for the script" in
        test(fail("Asked for the script"), givesError = false)(None)
    }
  }
}
