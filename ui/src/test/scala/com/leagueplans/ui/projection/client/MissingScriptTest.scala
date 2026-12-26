package com.leagueplans.ui.projection.client

import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

final class MissingScriptTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  /** Whether the script is taken to have gone, after the worker gives an error if there's to be one */
  private def test(answer: => js.Promise[Int], givesError: Boolean = true)(expected: Boolean): Future[Assertion] = {
    val worker = new dom.EventTarget
    val missing = MissingScript.of(worker, () => answer).observe(using ManualOwner())
    if (givesError) worker.dispatchEvent(new dom.Event("error")): Unit
    // Long enough for the answer to be heard
    (0 until 10).foldLeft(Future.unit)((previous, _) => previous.flatMap(_ => Future.unit))
      .map(_ => missing.now() shouldBe expected)
  }

  "A worker's script" - {
    "has gone if the worker fails, and the site no longer has it" in
      test(js.Promise.resolve(404))(expected = true)

    "hasn't gone if an error was thrown inside the worker" in
      test(js.Promise.resolve(200))(expected = false)

    "isn't said to have gone if the connection was lost" in
      test(js.Promise.reject("Failed to fetch"))(expected = false)

    "isn't said to have gone if the site can't answer for now" in
      test(js.Promise.resolve(503))(expected = false)

    "isn't asked for again while the worker works" in
      test(fail("Asked for the script"), givesError = false)(expected = false)
  }
}
