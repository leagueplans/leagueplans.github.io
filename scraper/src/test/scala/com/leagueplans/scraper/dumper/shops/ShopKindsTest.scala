package com.leagueplans.scraper.dumper.shops

import com.leagueplans.scraper.dumper.shops.ShopKinds.{Equipment, Stock}
import com.leagueplans.scraper.wiki.model.ShopPage
import io.circe.Json
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopKindsTest extends AnyFreeSpec with Matchers with EitherValues {
  private val ordinary = Stock(List("Knife"), equipment = List.empty, takesCoins = true, takesAnything = true)

  private def kinds(
    page: String = "Shop",
    icon: Option[String] = None,
    isGardener: Boolean = false,
    stock: Stock = ordinary
  ): List[String] =
    ShopKinds.of(page, Some(ShopPage(icon, Vector.empty)), isGardener, stock)

  private def weapon(style: String): Equipment = Equipment("", "weapon", Some(style))
  private def worn(slot: String): Equipment = Equipment("", slot, None)

  "ShopKinds" - {
    "reads equipment" in {
      Json.obj(
        "page_name_sub" -> Json.fromString("Rune thrownaxe"),
        "equipment_slot" -> Json.fromString("weapon"),
        "combat_style" -> Json.fromString("Thrown")
      ).as[Equipment].value shouldBe Equipment("Rune thrownaxe", "weapon", Some("thrown"))
      Json.obj("page_name_sub" -> Json.fromString("Cape")).as[Equipment].value shouldBe Equipment("Cape", "", None)
    }

    "goes by the map's icon, whatever its case" in {
      kinds(icon = Some("General store")) shouldBe List("General stores")
      kinds(icon = Some("clothes shop")) shouldBe List("Clothes, silk, and fur")
    }

    "goes by a hand-made list ahead of the icon" in {
      kinds("White Knight Armoury", icon = Some("Sword shop")) shouldBe List("Armour")
    }

    "gives none if nothing says" in {
      kinds() shouldBe List.empty
      kinds(icon = Some("Bank")) shouldBe List.empty
      kinds(icon = Some("Rope trader")) shouldBe List.empty
    }

    "says which icons aren't known" in {
      ShopKinds.isUnknown("Bank") shouldBe false
      ShopKinds.isUnknown("Pub") shouldBe false
      ShopKinds.isUnknown("Lighthouse") shouldBe true
    }

    "recognises gardeners, capes, and rewards" in {
      kinds(isGardener = true) shouldBe List("Farming")
      kinds(stock = ordinary.copy(List("Team-1 cape", "Team-10 cape"))) shouldBe List("Team capes")
      kinds(stock = ordinary.copy(List("Attack cape", "Attack cape(t)", "Attack hood"))) shouldBe List("Skill capes")
      kinds(stock = ordinary.copy(takesCoins = false)) shouldBe List("Rewards")
      kinds(stock = ordinary.copy(takesCoins = false, takesAnything = false)) shouldBe List.empty
    }

    "puts woodcutting shops under their usual kind too" in {
      kinds("Bob's Brilliant Axes.", icon = Some("Axe shop")) shouldBe List("Woodcutting", "Melee weapons")
      kinds("Forestry Shop", stock = ordinary.copy(takesCoins = false)) shouldBe List("Woodcutting")
    }

    "puts shops that sell ore as well as gems under both" in {
      kinds("TzHaar-Hur-Lek's Ore and Gem Store.", icon = Some("Gem shop")) shouldBe List("Mining", "Crafting")
    }

    "puts a shop under each sort of equipment that's a fifth of what it sells" in {
      def forEquipment(equipment: Equipment*): List[String] =
        kinds(
          icon = Some("Sword shop"),
          stock = ordinary.copy(List.fill(10)("Something"), equipment = equipment.toList)
        )

      forEquipment(worn("ammo"), weapon("bow")) shouldBe List("Melee weapons", "Archery")
      forEquipment(worn("body"), worn("shield"), weapon("bow")) shouldBe List("Melee weapons", "Armour")
      forEquipment(weapon("staff"), weapon("powered wand"), worn("neck")) shouldBe List("Melee weapons")
    }

    "only looks at equipment in a shop for weapons or armour" in {
      kinds(icon = Some("General store"), stock = ordinary.copy(equipment = List(weapon("bow")))) shouldBe
        List("General stores")
    }
  }
}
