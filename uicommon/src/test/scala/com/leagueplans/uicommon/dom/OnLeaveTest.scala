package com.leagueplans.uicommon.dom

import com.leagueplans.uicommon.dom.OnLeave.Timing
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

final class OnLeaveTest extends AnyFreeSpec with Matchers {
  private final class Page {
    val done: mutable.ListBuffer[String] = mutable.ListBuffer.empty
    private val later = mutable.ListBuffer.empty[() => Unit]
    val timing: Timing = Timing(() => done += "saved", withoutMouse = () => done += "left", later += _)

    /** Lets go of the button, over what was pressed or over something else */
    def letGo(clicks: Boolean): Unit = {
      timing.release()
      if (clicks) {
        timing.finish()
        done += "clicked"
      }
      later.foreach(_.apply())
      later.clear()
    }
  }

  private def test(f: Page => Assertion): Assertion =
    f(Page())

  "OnLeave" - {
    "does what it's asked to without the mouse, straight away" in test { page =>
      page.timing.leave()
      page.done.toList shouldBe List("left")
    }

    "waits for the click when the mouse takes the focus, and goes before it" in test { page =>
      page.timing.press()
      page.timing.leave()
      page.done shouldBe empty
      page.letGo(clicks = true)
      page.done.toList shouldBe List("saved", "clicked")
    }

    "acts when the button is let go over something else" in test { page =>
      page.timing.press()
      page.timing.leave()
      page.letGo(clicks = false)
      page.done.toList shouldBe List("saved")
    }

    "does nothing for a click that leaves the focus in the box" in test { page =>
      page.timing.press()
      page.letGo(clicks = true)
      page.done.toList shouldBe List("clicked")
      page.timing.leave()
      page.done.toList shouldBe List("clicked", "left")
    }

    "acts if the box goes, or the mouse is pressed again, before the button is seen to be let go" in test { page =>
      page.timing.press()
      page.timing.leave()
      page.timing.press()
      page.done.toList shouldBe List("saved")
      page.timing.leave()
      page.timing.finish()
      page.done.toList shouldBe List("saved", "saved")
      page.letGo(clicks = false)
      page.done.toList shouldBe List("saved", "saved")
    }
  }
}
