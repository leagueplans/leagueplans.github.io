package com.leagueplans.uicommon.utils.scala

import com.leagueplans.uicommon.utils.scala.StringOps.takeWhole
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StringOpsTest extends AnyFreeSpec with Matchers {
  "StringOps" - {
    "takeWhole" - {
      "takes the start of a longer text" in {
        "Catch a shark".takeWhole(5) shouldEqual "Catch"
      }

      "takes all of a text that fits" in {
        "Fish 🎣".takeWhole(7) shouldEqual "Fish 🎣"
        "Fish".takeWhole(7) shouldEqual "Fish"
      }

      "leaves out an emoji that would be cut in half" in {
        "Fish 🎣 here".takeWhole(6) shouldEqual "Fish "
        "Fish 🎣 here".takeWhole(7) shouldEqual "Fish 🎣"
      }
    }
  }
}
