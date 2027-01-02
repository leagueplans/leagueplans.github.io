package com.leagueplans.ui.dom.planning.details

import com.leagueplans.common.model.ShopRefresh
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.player.shop.TestShops.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PurchaseDetailTest extends AnyFreeSpec with Matchers {
  private val twelve = buy(knife, 12)

  "PurchaseDetail" - {
    "says how the purchase is split up" in {
      PurchaseDetail.text(twelve, purchases) shouldBe "Bob's Bits · 5 a world, 3 worlds, the last 2"
      PurchaseDetail.text(twelve.copy(perRefresh = Some(4)), purchases) shouldBe "Bob's Bits · 4 a world, 3 worlds"
      PurchaseDetail.text(twelve, purchases.copy(refresh = ShopRefresh.Click)) shouldBe
        "Bob's Bits · In 4 clicks: 5, 5, 1, and 1"
    }

    "says how many the shop has on arrival, unless it's full" in {
      val short: Effect.BuyFromShop = twelve.copy(arrivalStock = Some(3))
      PurchaseDetail.text(short, purchases) shouldBe "Bob's Bits · 3 a world, 4 worlds · 3 in stock on arrival"
      PurchaseDetail.text(short, purchases.copy(refresh = ShopRefresh.Reopen)) should not include "arrival"
      PurchaseDetail.text(twelve.copy(arrivalStock = Some(5)), purchases) should not include "arrival"
    }

    "says when the price can't change, and when points aren't taken" in {
      PurchaseDetail.text(buy(feather, 200), purchases) shouldBe "Bob's Bits · The price never changes"
      PurchaseDetail.text(buy(helmet, 1), purchases) shouldBe
        "Bob's Bits · The price never changes · Points aren't taken off anything."
    }

    "only names the shop if it doesn't sell the item, or is gone" in {
      PurchaseDetail.text(buy(logs, 1), purchases) shouldBe "Bob's Bits"
      PurchaseDetail.text(twelve.copy(shop = gone), purchases) shouldBe "A shop that's no longer in the game"
    }

    "changes how many are bought each time" in {
      val change = PurchaseDetail.withEach(purchases)
      change(twelve, "2") shouldBe Right(twelve.copy(perRefresh = Some(2)))
      // As many as possible isn't tied to a number
      change(twelve.copy(perRefresh = Some(2)), "9") shouldBe Right(twelve)
      change(twelve, "0").isLeft shouldBe true
      change(twelve, "lots").isLeft shouldBe true
      change(Effect.SetBankPin, "2").isLeft shouldBe true
    }

    "changes the stock on arrival" in {
      val change = PurchaseDetail.withArrival(purchases)
      change(twelve, "2") shouldBe Right(twelve.copy(arrivalStock = Some(2)))
      change(twelve.copy(arrivalStock = Some(2)), "5") shouldBe Right(twelve)
    }
  }
}
