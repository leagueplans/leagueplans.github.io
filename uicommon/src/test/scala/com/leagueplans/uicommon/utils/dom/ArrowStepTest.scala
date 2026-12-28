package com.leagueplans.uicommon.utils.dom

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ArrowStepTest extends AnyFreeSpec with Matchers {
  "ArrowStep" - {
    "steps up and down with the arrow keys" in {
      ArrowStep.of("ArrowUp", hasModifier = false) shouldBe Some(1)
      ArrowStep.of("ArrowDown", hasModifier = false) shouldBe Some(-1)
    }

    "leaves the arrows that are shortcuts alone" in {
      ArrowStep.of("ArrowUp", hasModifier = true) shouldBe None
      ArrowStep.of("ArrowDown", hasModifier = true) shouldBe None
    }

    "leaves other keys alone" in {
      ArrowStep.of("ArrowLeft", hasModifier = false) shouldBe None
      ArrowStep.of("1", hasModifier = false) shouldBe None
    }
  }
}
