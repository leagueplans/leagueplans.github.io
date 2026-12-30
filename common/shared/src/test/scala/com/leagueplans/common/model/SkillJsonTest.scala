package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

/** Skill's JSON encoding. SkillTest covers its binary one, whose spec can't share these helpers */
final class SkillJsonTest extends JsonSpec {
  "Skill" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(skill: Skill, expected: String): Assertion =
        testRoundTripSerialisation(skill, Json.fromString(expected))

      "Agility" in test(Skill.Agility, "Agility")
      "Attack" in test(Skill.Attack, "Attack")
      "Construction" in test(Skill.Construction, "Construction")
      "Cooking" in test(Skill.Cooking, "Cooking")
      "Crafting" in test(Skill.Crafting, "Crafting")
      "Defence" in test(Skill.Defence, "Defence")
      "Farming" in test(Skill.Farming, "Farming")
      "Firemaking" in test(Skill.Firemaking, "Firemaking")
      "Fishing" in test(Skill.Fishing, "Fishing")
      "Fletching" in test(Skill.Fletching, "Fletching")
      "Herblore" in test(Skill.Herblore, "Herblore")
      "Hitpoints" in test(Skill.Hitpoints, "Hitpoints")
      "Hunter" in test(Skill.Hunter, "Hunter")
      "Magic" in test(Skill.Magic, "Magic")
      "Mining" in test(Skill.Mining, "Mining")
      "Prayer" in test(Skill.Prayer, "Prayer")
      "Ranged" in test(Skill.Ranged, "Ranged")
      "Runecraft" in test(Skill.Runecraft, "Runecraft")
      "Slayer" in test(Skill.Slayer, "Slayer")
      "Smithing" in test(Skill.Smithing, "Smithing")
      "Strength" in test(Skill.Strength, "Strength")
      "Thieving" in test(Skill.Thieving, "Thieving")
      "Woodcutting" in test(Skill.Woodcutting, "Woodcutting")
      "Sailing" in test(Skill.Sailing, "Sailing")
    }

    "refuses an unknown skill" in {
      Json.fromString("Dungeoneering").as[Skill].isLeft shouldBe true
    }
  }
}
