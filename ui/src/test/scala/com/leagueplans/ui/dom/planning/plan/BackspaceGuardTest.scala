package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.plan.BackspaceGuard.timeLimit
import org.scalajs.dom.KeyValue
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.{DurationInt, FiniteDuration}

final class BackspaceGuardTest extends AnyFreeSpec with Matchers {
  private val start = 10.minutes
  private val justInTime = timeLimit - 1.milli

  private def afterEnterInBox(): BackspaceGuard = {
    val guard = BackspaceGuard()
    guard.onKeyDown(KeyValue.Enter, isRepeat = false, inTextBox = true, start)
    guard
  }

  private def ignoresBackspace(guard: BackspaceGuard, time: FiniteDuration): Boolean = {
    guard.onKeyDown(KeyValue.Backspace, isRepeat = false, inTextBox = false, time)
    guard.ignores(KeyValue.Backspace)
  }

  "BackspaceGuard" - {
    "lets Backspace through at first" in {
      ignoresBackspace(BackspaceGuard(), start) shouldBe false
    }

    "once Enter is pressed in a text box" - {
      "ignores Backspace until the time limit" in {
        ignoresBackspace(afterEnterInBox(), start + justInTime) shouldBe true
        ignoresBackspace(afterEnterInBox(), start + timeLimit) shouldBe false
      }

      "starts the time again whenever it ignores Backspace" in {
        val guard = afterEnterInBox()
        ignoresBackspace(guard, start + justInTime) shouldBe true
        ignoresBackspace(guard, start + justInTime * 2) shouldBe true
        ignoresBackspace(guard, start + justInTime * 2 + timeLimit) shouldBe false
      }

      "lets every Backspace through once one has been" in {
        val guard = afterEnterInBox()
        ignoresBackspace(guard, start + timeLimit) shouldBe false
        ignoresBackspace(guard, start + timeLimit + 1.milli) shouldBe false
      }

      "still ignores Backspace after Enter is held for longer than the box is open" in {
        val guard = afterEnterInBox()
        guard.onKeyDown(KeyValue.Enter, isRepeat = true, inTextBox = false, start + 1.second)
        ignoresBackspace(guard, start + 2.seconds) shouldBe true
      }

      "lets Delete through" in {
        afterEnterInBox().ignores(KeyValue.Delete) shouldBe false
      }

      "lets Backspace through again after a click, or any other key" in {
        val clicked = afterEnterInBox()
        clicked.onClick()
        ignoresBackspace(clicked, start + 1.second) shouldBe false

        val typed = afterEnterInBox()
        typed.onKeyDown(KeyValue.ArrowDown, isRepeat = false, inTextBox = false, start + 1.second)
        ignoresBackspace(typed, start + 2.seconds) shouldBe false
      }
    }

    "lets Backspace through after Enter on anything else, such as a button" in {
      val guard = afterEnterInBox()
      guard.onKeyDown(KeyValue.Enter, isRepeat = false, inTextBox = false, start + 1.second)
      ignoresBackspace(guard, start + 2.seconds) shouldBe false
    }
  }
}
