package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import com.leagueplans.common.model.ShatteredRelicsTaskProperties.Category
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion

final class ShatteredRelicsTaskPropertiesTest extends JsonSpec {
  "ShatteredRelicsTaskProperties" - {
    "Category" - {
      "encoding values to and decoding values from an expected encoding" - {
        def test(category: Category, expected: String): Assertion =
          testRoundTripSerialisation(category, Json.fromString(expected))

        "Combat" in test(Category.Combat, "Combat")
        "Quest" in test(Category.Quest, "Quest")
        "Clues" in test(Category.Clues, "Clues")
        "General" in test(Category.General, "General")
        "SkillCat" in test(Category.SkillCat(Skill.Fishing), "Fishing")
      }

      "refuses an unknown category" in {
        Json.fromString("Raids").as[Category].isLeft shouldBe true
      }
    }

    "encoding values to and decoding values from an expected encoding" in {
      val (tier, category) = (LeagueTaskTier.Hard, Category.Quest)
      testRoundTripSerialisation(
        ShatteredRelicsTaskProperties(tier, category),
        Json.obj("tier" -> tier.asJson, "category" -> (category: Category).asJson)
      )
    }
  }
}
