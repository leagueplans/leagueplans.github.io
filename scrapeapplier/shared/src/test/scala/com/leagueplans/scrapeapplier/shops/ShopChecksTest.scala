package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.{AcceptedShops, Shop, ShopMode}
import com.leagueplans.scrapeapplier.shops.ShopSamples.*
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopChecksTest extends AnyFreeSpec with Matchers {
  private def test(shops: Shop*)(retired: (Int, Option[Int])*)(expected: String*): Assertion =
    ShopChecks.problems(AcceptedShops(
      nextID = 10,
      shops.toVector,
      retired.map((id, into) => Shop.ID(id) -> into.map(Shop.ID(_))).toMap
    )) shouldBe expected.toList

  "ShopChecks" - {
    "finds nothing wrong with ordinary shops" in {
      val lines = List(line(1), line(1, modes = Set(ShopMode.DemonicPactsLeague)), line(2, rising))
      test(shop(1, 10, None, lines*), shop(2, 10, Some("East")))(3 -> None, 4 -> Some(1))()
    }

    "finds two shops with one ID" in
      test(shop(1, 10, None), shop(1, 20, None))()("Several shops have the ID 1")

    "finds IDs that could be given out again" in
      test(shop(10, 10, None))(11 -> None)(
        "Shop 10 has an ID that's still to be given out, as the next is 10",
        "Shop 11 has an ID that's still to be given out, as the next is 10"
      )

    "finds retired shops that are still listed, or whose replacement isn't" in
      test(shop(1, 10, None))(1 -> None, 2 -> Some(3))(
        "Shop 1 is retired, but is still listed",
        "Shop 2 was replaced by shop 3, which isn't listed"
      )

    "finds an item that's sold twice" in
      test(shop(1, 10, None, line(5), line(5, fixed(1 -> 6))))()("Shop 1 sells item 5 on two sets of terms at once")

    "finds prices, amounts, and stock that make no sense" in
      test(shop(1, 10, None, line(5, fixed(0 -> 5)), line(6, fixed(1 -> 0)), line(7).copy(stock = Some(0))))()(
        "Shop 1 has a price or an amount below 1 for item 5",
        "Shop 1 has a price or an amount below 1 for item 6",
        "Shop 1 never has any of item 7 in stock"
      )
  }
}
