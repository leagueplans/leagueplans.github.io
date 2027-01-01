package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Shop, ShopMode, ShopRefresh}
import com.leagueplans.ui.model.player.shop.ShopCatalogue.Seller
import com.leagueplans.ui.model.player.shop.TestShops.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopCatalogueTest extends AnyFreeSpec with Matchers {
  "ShopCatalogue" - {
    // The same stock again for those who wear gloves, but for cheaper rope
    val gloves = shop.copy(
      id = Shop.ID(10),
      label = Some("Gloves"),
      lines = shop.lines.map(line => if (line.item == rope.id) line.copy(pricing = shop.lines.last.pricing, modes = Set.empty) else line).distinctBy(_.item)
    )
    val other = shop.copy(id = Shop.ID(11), pageID = 2, name = "Alice's Bits", lines = shop.lines.filter(_.item == knife.id))
    val catalogue = ShopCatalogue(purchases.copy(shops = Shops(List(shop, gloves, other))))
    val List(alices, bobs) = catalogue.pages.toList: @unchecked

    "puts a shop's stock tables together, with the shops by name" in {
      alices.name shouldBe "Alice's Bits"
      bobs.tables shouldBe List(shop, gloves)
      bobs.usual shouldBe Some(shop)
      catalogue.page(gloves.id) shouldBe Some(bobs)
    }

    "has no usual stock for a shop where it always depends on something" in {
      ShopPage(1, List(gloves, gloves.copy(id = Shop.ID(12), label = Some("Boots")))).usual shouldBe None
      ShopPage(1, List(gloves)).usual shouldBe Some(gloves)
    }

    "finds an item's sellers, with a shop once for each of its terms" in {
      catalogue.sellers(knife.id).map(seller => (seller.page, seller.tables)) shouldBe
        Vector((alices, List(other)), (bobs, List(shop, gloves)))
      catalogue.sellers(rope.id).map(_.tables) shouldBe Vector(List(shop), List(gloves))
      catalogue.shopsSelling(rope.id) shouldBe 1
      catalogue.sellers(logs.id) shouldBe empty
    }

    "leaves out what isn't sold in the game mode" in {
      catalogue.items should not contain skull.id
      val deadman = ShopCatalogue(Purchases(shops, ShopRefresh.Reopen, Some(ShopMode.Deadman)))
      deadman.sellers(skull.id) shouldBe Vector(Seller(deadman.pages.head, List(shop), shop.lines.find(_.item == skull.id).get))
    }

    "has an item once where a game mode has terms of its own" in {
      val gridMaster = ShopCatalogue(Purchases(shops, ShopRefresh.Click, Some(ShopMode.GridMaster)))
      gridMaster.stock(shop).filter(_.item == rope.id) shouldBe shop.lines.filter(_.modes(ShopMode.GridMaster))
      catalogue.stock(shop).filter(_.item == rope.id) shouldBe shop.lines.filter(line => line.item == rope.id && line.modes.isEmpty)
    }
  }
}
