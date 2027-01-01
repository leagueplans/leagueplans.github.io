package com.leagueplans.scraper.dumper.shops

import com.leagueplans.scraper.dumper.shops.ShopKinds.{Equipment, Stock}
import com.leagueplans.scraper.wiki.model.ShopPage
import io.circe.Json
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopKindsTest extends AnyFreeSpec with Matchers with EitherValues {
  private val ordinary = Stock(List("Knife"), recognised = 1, equipment = List.empty, takesCoins = true, takesAnything = true)

  private def kinds(
    page: String = "Shop",
    icon: Option[String] = None,
    isGardener: Boolean = false,
    stock: Stock = ordinary
  ): List[String] =
    ShopKinds.of(page, Some(ShopPage(icon, Vector.empty)), isGardener, stock)

  private def weapon(style: String): Equipment = Equipment("", "weapon", Some(style), rangedBonus = 0, magicBonus = 0)
  private def worn(slot: String): Equipment = Equipment("", slot, None, rangedBonus = 0, magicBonus = 0)

  "ShopKinds" - {
    "reads equipment" in {
      Json.obj(
        "page_name_sub" -> Json.fromString("Rune thrownaxe"),
        "equipment_slot" -> Json.fromString("weapon"),
        "combat_style" -> Json.fromString("Thrown"),
        "range_attack_bonus" -> Json.fromInt(36),
        "magic_attack_bonus" -> Json.fromInt(-1)
      ).as[Equipment].value shouldBe Equipment("Rune thrownaxe", "weapon", Some("thrown"), rangedBonus = 36, magicBonus = -1)
      Json.obj("page_name_sub" -> Json.fromString("Cape")).as[Equipment].value shouldBe
        Equipment("Cape", "", None, rangedBonus = 0, magicBonus = 0)
    }

    "goes by the map's icon, whatever its case" in {
      kinds(icon = Some("General store")) shouldBe List("General stores")
      kinds(icon = Some("clothes shop")) shouldBe List("Clothes, silk, and fur")
    }

    "goes by a hand-made list ahead of the icon" in {
      kinds("Keepa Kettilon's store", icon = Some("Fishing shop")) shouldBe List("Food and cooking")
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

    "puts a shop under each sort of equipment that it sells" in {
      def forEquipment(icon: String, equipment: Equipment*): List[String] =
        kinds(
          icon = Some(icon),
          stock = ordinary.copy(List.fill(10)("Something"), equipment = equipment.toList)
        )

      forEquipment("Sword shop", weapon("bow")) shouldBe List("Melee weapons", "Archery")
      forEquipment("Sword shop", worn("ammo"), worn("body")) shouldBe List("Melee weapons", "Archery", "Armour")
      forEquipment("Sword shop", weapon("staff")) shouldBe List("Melee weapons", "Magic")
      forEquipment("Sword shop", worn("neck"), weapon("unarmed"), worn("weapon")) shouldBe List("Melee weapons")
      forEquipment("Magic shop", worn("head")) shouldBe List("Magic", "Armour")
    }

    "puts armour that helps with ranged or magic under those too" in {
      def forArmour(equipment: Equipment): List[String] =
        kinds(icon = Some("Platebody shop"), stock = ordinary.copy(equipment = List(equipment)))

      forArmour(worn("legs").copy(rangedBonus = 8, magicBonus = -10)) shouldBe List("Armour", "Archery")
      forArmour(worn("body").copy(rangedBonus = -10, magicBonus = 20)) shouldBe List("Armour", "Magic")
      forArmour(worn("shield")) shouldBe List("Armour")
    }

    "goes by the equipment in a shop that sells mostly that, if nothing else says" in {
      def forStock(page: String, others: Int, equipment: Equipment*): List[String] =
        kinds(
          page,
          stock = ordinary.copy(recognised = equipment.size + others, equipment = equipment.toList)
        )

      forStock("Shop", others = 1, weapon("bow"), worn("body")) shouldBe List("Archery", "Armour")
      forStock("Shop", others = 2, weapon("bow"), worn("body")) shouldBe List.empty
      forStock("Shop", others = 0, worn("neck")) shouldBe List.empty
      forStock("Flower Girl", others = 0, weapon("blunt")) shouldBe List.empty
      forStock("Forestry Shop", others = 0, worn("body")) shouldBe List("Woodcutting")
      forStock("Ali's Discount Wares.", others = 0, worn("legs")) shouldBe List("Clothes, silk, and fur")
      forStock("Shop", others = 0, weapon("blunt").copy(item = "Oak blackjack(d)")) shouldBe List.empty
    }

    "puts shops that sell mostly runes under magic" in {
      def forNames(names: String*): List[String] =
        kinds(stock = ordinary.copy(names.toList))

      forNames("Air rune", "Mind rune pack", "Knife") shouldBe List("Magic")
      forNames("Air rune", "Knife") shouldBe List.empty
      forNames("Rune dagger", "Rune essence") shouldBe List.empty
    }

    "puts a shop under both of the kinds listed for it" in {
      kinds("Malignius Mortifer") shouldBe List("Clothes, silk, and fur", "Farming")
    }

    "only looks at equipment in a shop for weapons or armour" in {
      kinds(icon = Some("General store"), stock = ordinary.copy(equipment = List(weapon("bow")))) shouldBe
        List("General stores")
    }
  }
}
