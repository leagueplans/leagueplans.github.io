package com.leagueplans.ui.dom.plans.actions

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Completion, Effect, EffectList, Plan, Repetitions, Step}
import com.leagueplans.ui.model.player.mode.Armageddon
import com.leagueplans.ui.model.player.skill.Exp
import com.leagueplans.ui.storage.ExportedPlanDecoder
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{EitherValues, OptionValues}

import scala.util.Using

final class PlanDownloadTest extends AnyFreeSpec with Matchers with EitherValues with OptionValues {
  private val child = Step("Child").deepCopy(
    directEffects = EffectList(List(Effect.GainExp(Skill.Agility, 10, Exp(8)))),
    repetitions = Repetitions.Fixed(3)
  )
  private val parent = Step("Parent")
  private val other = Step("Other")
  private val plan = Plan(
    "My plan",
    Forest.from(
      List(parent, child, other).map(step => step.id -> step).toMap,
      Map(parent.id -> List(child.id), child.id -> List.empty, other.id -> List.empty),
      List(other.id, parent.id)
    ),
    Armageddon.settings,
    Completion(Set(child.id))
  )

  "PlanDownload" - {
    "makes a file from the page's plan that imports as the same plan, with no steps done" in {
      Using(new ManualOwner) { owner =>
        var imported = Option.empty[Plan]
        ExportedPlanDecoder.decode(PlanDownload.toExport(plan)).foreach { result =>
          imported = Some(result.value._2)
        }(using owner)
        imported.value shouldEqual plan.copy(completion = Completion.none)
      }(using _.killSubscriptions()).get
    }
  }
}
