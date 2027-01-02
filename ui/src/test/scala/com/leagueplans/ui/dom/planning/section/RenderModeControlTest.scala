package com.leagueplans.ui.dom.planning.section

import com.leagueplans.ui.dom.planning.section.RenderModeControl.Shape
import com.leagueplans.ui.dom.planning.RenderMode
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RenderModeControlTest extends AnyFreeSpec with Matchers {
  private val plain = Shape(repeats = false, hasSubsteps = false)
  private val parent = Shape(repeats = false, hasSubsteps = true)
  private val repeated = Shape(repeats = true, hasSubsteps = false)
  private val repeatedParent = Shape(repeats = true, hasSubsteps = true)

  "RenderModeControl" - {
    "the option for the end of the step" - {
      "is named for what comes last" in {
        RenderModeControl.labelAfterAllReps(parent) shouldBe Some("After its substeps")
        RenderModeControl.labelAfterAllReps(repeated) shouldBe Some("After the last time")
        RenderModeControl.labelAfterAllReps(repeatedParent) shouldBe Some("After the last time")
      }

      "isn't there for a step that runs once and has no substeps" in {
        RenderModeControl.labelAfterAllReps(plain) shouldBe None
      }
    }

    "a mode is kept" - {
      "while the focused step has it" in {
        RenderMode.values.foreach(mode => RenderModeControl.available(mode, Some("After its substeps")) shouldBe mode)
      }

      "unless it's the end of a step with no such option, which shows the step's own effects" in {
        RenderModeControl.available(RenderMode.Before, None) shouldBe RenderMode.Before
        RenderModeControl.available(RenderMode.AfterEffects, None) shouldBe RenderMode.AfterEffects
        RenderModeControl.available(RenderMode.AfterAllReps, None) shouldBe RenderMode.AfterEffects
      }
    }

    "tooltips only mention the substeps and repetitions that the step has" in {
      List(plain, parent, repeated, repeatedParent).map(RenderModeControl.modeTooltip(RenderMode.Before, _)).distinct shouldBe
        List("Your character just before this step")

      List(plain, parent, repeated, repeatedParent).map(RenderModeControl.modeTooltip(RenderMode.AfterEffects, _)) shouldBe List(
        "Your character after this step",
        "Your character after this step's own effects, before its substeps",
        "Your character after the first time through this step",
        "Your character after this step's own effects, the first time through, before its substeps"
      )

      List(parent, repeated, repeatedParent).map(RenderModeControl.modeTooltip(RenderMode.AfterAllReps, _)) shouldBe List(
        "Your character once this step and its substeps are done",
        "Your character once this step has finished repeating",
        "Your character once this step and its substeps have finished repeating"
      )
    }
  }
}
