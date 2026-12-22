package com.leagueplans.ui.dom.browser

import com.leagueplans.ui.dom.browser.BrowserCheck.{Device, Problem}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

final class BrowserCheckTest extends AnyFreeSpec with Matchers {
  private val desktop = Device(hasTouchscreen = false, hasMouse = true, screenWidth = 1920, screenHeight = 1080)
  private val phone = Device(hasTouchscreen = true, hasMouse = false, screenWidth = 393, screenHeight = 852)

  private def check(device: Device, supported: Boolean = true, phoneDismissed: Boolean = false): Option[Problem] =
    BrowserCheck.check(supported, device, phoneDismissed)

  "check" - {
    "finds nothing wrong on a desktop" in {
      check(desktop) shouldBe None
    }

    "finds a phone, whichever way round it's held" in {
      check(phone) shouldBe Some(Problem.Phone)
      check(phone.copy(screenWidth = 852, screenHeight = 393)) shouldBe Some(Problem.Phone)
    }

    "doesn't take other devices for phones" - {
      "a tablet" in {
        check(phone.copy(screenWidth = 768, screenHeight = 1024)) shouldBe None
      }

      "a laptop with a touchscreen" in {
        check(desktop.copy(hasTouchscreen = true)) shouldBe None
      }

      "a phone with a mouse" in {
        check(phone.copy(hasMouse = true)) shouldBe None
      }

      "a desktop with a small screen" in {
        check(desktop.copy(screenWidth = 800, screenHeight = 480)) shouldBe None
      }
    }

    "doesn't mention phones again once dismissed" in {
      check(phone, phoneDismissed = true) shouldBe None
    }

    "finds an unsupported browser on any device, even if phones were dismissed" in {
      check(desktop, supported = false) shouldBe Some(Problem.Unsupported)
      check(phone, supported = false, phoneDismissed = true) shouldBe Some(Problem.Unsupported)
    }
  }

  "isSupported" - {
    val function: js.Function0[Unit] = () => ()

    def browser(): js.Dynamic =
      js.Dynamic.literal(
        SharedWorker = function,
        navigator = js.Dynamic.literal(
          storage = js.Dynamic.literal(getDirectory = function),
          locks = js.Dynamic.literal(request = function)
        ),
        FileSystemFileHandle = js.Dynamic.literal(
          prototype = js.Dynamic.literal(createWritable = function, move = function)
        )
      )

    "accepts a browser with everything the planner needs" in {
      BrowserCheck.isSupported(browser()) shouldBe true
    }

    List(
      List("SharedWorker"),
      List("navigator", "storage"),
      List("navigator", "storage", "getDirectory"),
      List("navigator", "locks"),
      List("FileSystemFileHandle"),
      List("FileSystemFileHandle", "prototype", "createWritable"),
      List("FileSystemFileHandle", "prototype", "move")
    ).foreach(path =>
      s"refuses a browser without ${path.mkString(".")}" in {
        val global = browser()
        val parent = path.init.foldLeft(global)((parent, name) => parent.selectDynamic(name))
        js.special.delete(parent, path.last)
        BrowserCheck.isSupported(global) shouldBe false
      }
    )
  }
}
