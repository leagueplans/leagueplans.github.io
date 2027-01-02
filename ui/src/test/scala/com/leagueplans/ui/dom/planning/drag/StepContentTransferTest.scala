package com.leagueplans.ui.dom.planning.drag

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, Skill}
import com.leagueplans.ui.dom.planning.drag.DragSession.Dragged
import com.leagueplans.ui.model.plan.{ItemChange, ItemQuantity}
import com.leagueplans.ui.model.plan.{Effect, EffectList, Requirement, Step, StepDetails}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.player.item.ItemRules
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.{GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StepContentTransferTest extends AnyFreeSpec with Matchers {
  private val attackExp = Effect.GainExp(Skill.Attack, 1, Exp(100))
  private val logs = Effect.AddItem(Item.ID(1511), ItemChange.By(5), Depository.Kind.Inventory, note = false)
  private val agility50 = Requirement.SkillLevel(Skill.Agility, Level(50))

  private val items: Item.ID => Item = id =>
    Item(
      id,
      gameID = None,
      s"Item $id",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path(s"$id/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      equipmentType = None,
      infobox = InfoboxKey(id, List.empty)
    )

  private def transfer(
    dragged: Dragged.DraggedStepContent,
    source: Step,
    target: Step,
    sourcePlayerBefore: Option[Player] = None
  ) =
    StepContentTransfer(dragged, source, target, ItemRules(items, Purchases.none), sourcePlayerBefore)

  private def step(id: String, effects: List[Effect] = List.empty, requirements: List[Requirement] = List.empty): Step =
    Step(Step.ID.fromString(id), StepDetails(id).copy(directEffects = EffectList(effects), requirements = requirements))

  "StepContentTransfer" - {
    "moves an effect to the end of the target's effects" in {
      val source = step("source", effects = List(attackExp, logs))
      val target = step("target", effects = List(Effect.UnlockSkill(Skill.Sailing)))

      val moved = transfer(Dragged.DraggedEffect(source.id, 0, attackExp), source, target)

      moved.map(_.source.directEffects.underlying) shouldBe Some(List(logs))
      moved.map(_.target.directEffects.underlying) shouldBe Some(List(Effect.UnlockSkill(Skill.Sailing), attackExp))
    }

    "merges a moved effect into a matching one" in {
      val source = step("source", effects = List(attackExp))
      val target = step("target", effects = List(Effect.GainExp(Skill.Attack, 2, Exp(100))))

      transfer(Dragged.DraggedEffect(source.id, 0, attackExp), source, target)
        .map(_.target.directEffects.underlying) shouldBe Some(List(Effect.GainExp(Skill.Attack, 3, Exp(100))))
    }

    "merges the effects left behind where they can now merge" in {
      def withdraw(n: Int, item: Int) =
        Effect.MoveItem(Item.ID(item), ItemQuantity.Exact(n), Depository.Kind.Bank, false, Depository.Kind.Inventory, false)
      val removeLobsters = Effect.AddItem(Item.ID(379), ItemChange.By(-3), Depository.Kind.Inventory, note = false)
      val source = step("source", effects = List(withdraw(2, 1511), removeLobsters, withdraw(3, 1511)))

      transfer(Dragged.DraggedEffect(source.id, 1, removeLobsters), source, step("target"))
        .map(_.source.directEffects.underlying) shouldBe Some(List(withdraw(5, 1511)))
    }

    "drops what's left doing nothing in the source, but not in the target, whose player isn't known" in {
      val nothingHeld =
        Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Set.empty), GridStatus(Set.empty))
      // Emptying the inventory takes the place of adding to it, and there's nothing else to remove
      val empty = Effect.AddItem(Item.ID(1511), ItemChange.Empty, Depository.Kind.Inventory, note = false)

      transfer(
        Dragged.DraggedEffect(Step.ID.fromString("source"), 1, attackExp),
        step("source", effects = List(logs, attackExp, empty)),
        step("target"),
        Some(nothingHeld)
      ).map(_.source.directEffects.underlying) shouldBe Some(List.empty)

      transfer(
        Dragged.DraggedEffect(Step.ID.fromString("source"), 0, empty),
        step("source", effects = List(empty)),
        step("target", effects = List(logs)),
        Some(nothingHeld)
      ).map(_.target.directEffects.underlying) shouldBe Some(List(empty))
    }

    "moves a requirement, merging it with the target's requirements" in {
      val axe = Requirement.Holds(Item.ID(1351), Requirement.Where.Inventory)
      val source = step("source", requirements = List(axe, agility50))
      val target = step("target", requirements = List(Requirement.SkillLevel(Skill.Agility, Level(30))))

      val moved = transfer(Dragged.DraggedRequirement(source.id, 1, agility50), source, target)

      moved.map(_.source.requirements) shouldBe Some(List(axe))
      moved.map(_.target.requirements) shouldBe Some(List(agility50))
    }

    "does nothing if the effect or requirement is no longer where the drag found it" in {
      val agility30 = Requirement.SkillLevel(Skill.Agility, Level(30))
      val source = step("source", effects = List(logs, attackExp), requirements = List(agility30))
      val target = step("target")

      transfer(Dragged.DraggedEffect(source.id, 0, attackExp), source, target) shouldBe None
      transfer(Dragged.DraggedEffect(source.id, 2, attackExp), source, target) shouldBe None
      transfer(Dragged.DraggedRequirement(source.id, 0, agility50), source, target) shouldBe None
    }
  }
}
