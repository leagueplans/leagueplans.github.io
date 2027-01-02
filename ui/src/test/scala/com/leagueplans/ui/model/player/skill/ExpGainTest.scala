package com.leagueplans.ui.model.player.skill

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.plan.ExpTarget
import com.leagueplans.ui.model.player.skill.ExpGain.{Draft, Problem, TargetKind}
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ExpGainTest extends AnyFreeSpec with Matchers with EitherValues {
  private def gain(
    actions: String = "1",
    each: String = "",
    target: String = "",
    kind: TargetKind = TargetKind.Level,
    current: Exp = Exp(0),
    multiplier: Double = 1
  ): Either[Problem, ExpGain.Gain] =
    ExpGain(Draft(actions, each, target, kind), Skill.Woodcutting, current, multiplier)

  "ExpGain" - {
    "multiplies actions by the exp each gives, keeping tenths" in {
      val result = gain(actions = "3", each = "12.5").value
      result.base shouldBe Exp(37.5)
      (result.actions, result.expEach) shouldBe (3, Some(Exp(12.5)))
    }

    "is a single action when no actions are typed" in {
      gain(each = "25").value.actions shouldBe 1
    }

    "previews the exp after the multiplier, and the level it ends on" in {
      val result = gain(each = "100", multiplier = 2).value
      (result.gained, result.from, result.to) shouldBe (Exp(200), Level.L1, Level.L3)
    }

    "is incomplete until there's exp each or a target" in {
      gain() shouldBe Left(Problem.Incomplete)
      gain(actions = "40") shouldBe Left(Problem.Incomplete)
    }

    "explains what can't be used" in {
      gain(each = "nothing") shouldBe a[Left[Problem.Invalid, ?]]
      gain(actions = "0", each = "25") shouldBe a[Left[Problem.Invalid, ?]]
      gain(target = "30.5") shouldBe a[Left[Problem.Invalid, ?]]
    }

    "takes a comma only where it marks thousands" in {
      gain(each = "1,250.5").value.base shouldBe Exp(1250.5)
      gain(actions = "1,000", each = "2").value.actions shouldBe 1000
      gain(target = "1,000", kind = TargetKind.Exp).value.target shouldBe Some(ExpTarget.AtExp(Exp(1000)))
      val usePoint = Left(Problem.Invalid("Use a point for decimals, as in 17.5."))
      gain(each = "17,5") shouldBe usePoint
      gain(target = "1.234,5", kind = TargetKind.Exp) shouldBe usePoint
      gain(actions = "12,50", each = "2") shouldBe Left(Problem.Invalid("Type a number of actions from 1."))
      gain(target = "3,0") shouldBe Left(Problem.Invalid("Type a level from 2 to 99, such as 30."))
    }

    "with a target level" - {
      "counts the actions that reach it, with the multiplier" in {
        // 1,154 exp to level 10 at 10 exp each and 5× is 23.08 actions
        val result = gain(each = "10", target = "10", multiplier = 5).value
        result.actionsToTarget shouldBe Some(24)
        result.base shouldBe Exp(240)
        (result.actions, result.expEach) shouldBe (24, Some(Exp(10)))
      }

      "counts exactly when the exp divides evenly" in {
        // 83 exp to level 2
        gain(each = "83", target = "2").value.actionsToTarget shouldBe Some(1)
      }

      "takes the target over the actions typed" in {
        gain(actions = "500", each = "83", target = "2").value.base shouldBe Exp(83)
      }

      "gains the least exp that reaches it when there's no exp each" in {
        // Level 10 needs 1,154 exp
        gain(target = "10", current = Exp(154)).value.base shouldBe Exp(1000)
        gain(target = "10", current = Exp(154), multiplier = 5).value.base shouldBe Exp(200)
      }

      "passes it when no base exp comes to exactly what it needs" in {
        // 83 exp to level 2, but base exp comes in tenths, so at 3× it's gained 0.3 at a time
        val result = gain(target = "2", multiplier = 3).value
        (result.base, result.gained) shouldBe (Exp.tenths(277), Exp.tenths(831))
      }

      "accepts a level that's already reached, saying that it gains nothing" in {
        val result = gain(target = "5", current = Exp(500)).value
        result.target shouldBe Some(ExpTarget.AtLevel(Level(5)))
        (result.base, result.gained, result.actionsToTarget) shouldBe (Exp(0), Exp(0), None)
        result.nothingYet shouldBe Some("Woodcutting is already level 5, so this gains nothing for now.")
      }

      "takes no actions to reach a level that's already reached" in {
        val result = gain(each = "25", target = "4", current = Exp(500)).value
        (result.actions, result.actionsToTarget, result.expEach) shouldBe (0, Some(0), Some(Exp(25)))
        result.nothingYet shouldBe defined
      }

      "says nothing of the sort about a level that's still to reach" in {
        gain(target = "6", current = Exp(500)).value.nothingYet shouldBe None
      }

      "refuses a level that every skill starts at, or past 99" in {
        gain(target = "1") shouldBe a[Left[Problem.Invalid, ?]]
        gain(target = "-3") shouldBe a[Left[Problem.Invalid, ?]]
        gain(target = "100") shouldBe a[Left[Problem.Invalid, ?]]
      }
    }

    "with a target in exp" - {
      "counts the actions that reach it" in {
        gain(each = "25", target = "1000", kind = TargetKind.Exp).value.actionsToTarget shouldBe Some(40)
      }

      "accepts exp that's already reached, saying that it gains nothing" in {
        val result = gain(target = "1000", kind = TargetKind.Exp, current = Exp(1500)).value
        result.target shouldBe Some(ExpTarget.AtExp(Exp(1000)))
        result.gained shouldBe Exp(0)
        result.nothingYet shouldBe Some("Woodcutting already has 1,500 xp, so this gains nothing for now.")
        gain(target = "200000000", kind = TargetKind.Exp, current = Exp.max).value.nothingYet shouldBe defined
      }

      "refuses no exp, or exp past 200M" in {
        gain(target = "0", kind = TargetKind.Exp) shouldBe a[Left[Problem.Invalid, ?]]
        gain(target = "200000001", kind = TargetKind.Exp) shouldBe a[Left[Problem.Invalid, ?]]
      }

      "reaches 200M, though rounding up would pass it" in {
        val result = gain(target = "200000000", kind = TargetKind.Exp, multiplier = 3).value
        result.gained shouldBe Exp.max
      }
    }

    "gains nothing towards a target where the skill gains no exp" in {
      ExpGain.toTarget(Exp(83), current = Exp(0), each = Some(Exp(10)), multiplier = 0) shouldBe ExpGain.ToTarget(Some(0), Exp(0))
      ExpGain.toTarget(Exp(83), current = Exp(0), each = None, multiplier = 0) shouldBe ExpGain.ToTarget(None, Exp(0))
    }

    "refuses a gain that would pass 200M exp" in {
      gain(actions = "1000", each = "1000000") shouldBe a[Left[Problem.Invalid, ?]]
      gain(each = "150000000", current = Exp(100000000)) shouldBe a[Left[Problem.Invalid, ?]]
      // Past what an Int holds in tenths
      gain(each = "500000000") shouldBe a[Left[Problem.Invalid, ?]]
      gain(each = "500000000", target = "10") shouldBe a[Left[Problem.Invalid, ?]]
    }
  }
}
