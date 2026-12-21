package com.leagueplans.uicommon.utils.dom

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class CommandKeyTest extends AnyFreeSpec with Matchers {
  "CommandKey" - {
    "isApple" - {
      "recognises Apple's platforms, as either API reports them" in {
        List("macOS", "MacIntel", "iPhone", "iPad", "iPod").foreach(CommandKey.isApple(_) shouldBe true)
      }

      "treats everything else as not Apple's" in {
        List("Windows", "Win32", "Linux x86_64", "Android", "Chrome OS", "").foreach(CommandKey.isApple(_) shouldBe false)
      }
    }
  }
}
