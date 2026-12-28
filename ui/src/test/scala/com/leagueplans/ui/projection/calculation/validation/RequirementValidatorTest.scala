package com.leagueplans.ui.projection.calculation.validation

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, InfoboxKey, Item, Skill}
import com.leagueplans.ui.model.plan.Requirement.{And, Holds, Or, SkillLevel, Where}
import com.leagueplans.ui.model.plan.{Plan, Requirement}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RequirementValidatorTest extends AnyFreeSpec with Matchers {
  private val axe =
    Item(
      Item.ID(1),
      gameID = None,
      "Rune axe",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      Some(EquipmentType.Weapon),
      infobox = InfoboxKey(1, List.empty)
    )

  private val cache = Cache(Map(axe.id -> axe), Map.empty, Map.empty, Map.empty, Map.empty)

  private def holding(kind: Option[Depository.Kind]): Player =
    Player(
      Stats(),
      kind.map(k => k -> Depository(Map((axe.id, false) -> 1), k)).toMap,
      Set.empty,
      Set.empty,
      LeagueStatus(0, Set.empty, Set.empty),
      GridStatus(Set.empty)
    )

  private def errors(requirement: Requirement, player: Player): List[String] =
    RequirementValidator.validate(requirement)(player, Plan.Settings.Deferred(MainGame), cache)

  "RequirementValidator" - {
    "accepts an item held where it's required" in {
      errors(Holds(axe.id, Where.Inventory), holding(Some(Kind.Inventory))) shouldBe empty
      errors(Holds(axe.id, Where.Equipped), holding(Some(Kind.EquipmentSlot.Weapon))) shouldBe empty
      errors(Holds(axe.id, Where.InventoryOrEquipped), holding(Some(Kind.Inventory))) shouldBe empty
      errors(Holds(axe.id, Where.InventoryOrEquipped), holding(Some(Kind.EquipmentSlot.Weapon))) shouldBe empty
    }

    "gives one error for an item that isn't held where it's required" in {
      errors(Holds(axe.id, Where.InventoryOrEquipped), holding(Some(Kind.Bank))) shouldBe
        List("Rune axe isn't in the inventory or worn at the start of this step")
      errors(Holds(axe.id, Where.Equipped), holding(Some(Kind.Inventory))) shouldBe List("Rune axe isn't worn at the start of this step")
    }

    "accepts a skill at the level it needs, or above" in {
      def fishing(level: Int): Player = holding(None).copy(stats = Stats(Skill.Fishing -> Level(level).bound))
      val requirement = SkillLevel(Skill.Fishing, Level(50))
      errors(requirement, fishing(50)) shouldBe empty
      errors(requirement, fishing(51)) shouldBe empty
      errors(requirement, fishing(49)) shouldBe List("Fishing is below level 50 at the start of this step")
    }

    "combining requirements" - {
      val (met, unmet) = (SkillLevel(Skill.Fishing, Level(1)), SkillLevel(Skill.Fishing, Level(50)))
      val otherUnmet = SkillLevel(Skill.Cooking, Level(20))
      val unmetError = "Fishing is below level 50 at the start of this step"
      val otherUnmetError = "Cooking is below level 20 at the start of this step"
      val player = holding(None)

      "with and needs both, and gives an error for each that isn't met" in {
        errors(And(met, met), player) shouldBe empty
        errors(And(met, unmet), player) shouldBe List(unmetError)
        errors(And(unmet, met), player) shouldBe List(unmetError)
        errors(And(unmet, otherUnmet), player) shouldBe List(unmetError, otherUnmetError)
      }

      "with or needs either, and gives an error for each when neither is met" in {
        errors(Or(met, unmet), player) shouldBe empty
        errors(Or(unmet, met), player) shouldBe empty
        errors(Or(unmet, otherUnmet), player) shouldBe List(unmetError, otherUnmetError)
      }
    }
  }
}
