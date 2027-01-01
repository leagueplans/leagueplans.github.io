package com.leagueplans.appdatabuilder

import cats.data.NonEmptyList
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.{AcceptedItems, AcceptedShops, InfoboxKey, Item, ItemData, Shop, ShopCurrency, ShopLine}
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AppShopsTest extends AnyFreeSpec with Matchers {
  private def key(id: Int): InfoboxKey = InfoboxKey(pageID = id, List.empty)

  private def data(name: String): ItemData =
    ItemData(
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one(ItemData.Image(Item.Image.Bin(1), "png", "", "")),
      Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private val items =
    AcceptedItems(
      nextID = 10,
      Vector(1, 2).map(id => (key(id), Item.ID(id), data(s"Item $id"))),
      retired = Map(
        Item.ID(3) -> Retirement.MergedInto(Item.ID(2)),
        Item.ID(4) -> Retirement.Gone(key(4), data("Item 4")),
        Item.ID(5) -> Retirement.MergedInto(Item.ID(4))
      )
    )

  private def fixed(currency: Int): Pricing =
    Pricing.Fixed(NonEmptyList.one(Offer(1, List(Cost(ShopCurrency.OfItem(Item.ID(currency)), 5)))))

  private def rising(currency: Int): Pricing =
    Pricing.Rising(ShopCurrency.OfItem(Item.ID(currency)), value = 6, markup = 1300, rise = 30)

  private def line(item: Int, pricing: Pricing = fixed(1)): ShopLine =
    ShopLine(Item.ID(item), pricing, stock = None, restockTicks = None, modes = Set.empty, label = None)

  private def shops(lines: ShopLine*): AcceptedShops =
    AcceptedShops(
      nextID = 8,
      Vector(Shop(Shop.ID(7), 70, "Shop", None, List.empty, List.empty, 0, lines.toVector)),
      Map(Shop.ID(6) -> None)
    )

  private def test(before: ShopLine*)(after: ShopLine*): Assertion =
    AppShops.from(shops(before*), items) shouldBe Right(shops(after*))

  private def testProblems(lines: ShopLine*)(problems: String*): Assertion =
    AppShops.from(shops(lines*), items) shouldBe Left(problems.toList)

  "AppShops" - {
    "leaves shops alone if their items are all accepted" in
      test(line(1), line(2, rising(1)))(line(1), line(2, rising(1)))

    "follows items that were merged into another" in
      test(line(3, fixed(3)), line(1, rising(3)))(line(2, fixed(2)), line(1, rising(2)))

    "sells an item once if two were merged" in
      test(line(2), line(3))(line(2))

    "leaves out things for sale that have gone" in
      test(line(1), line(4), line(5))(line(1))

    "refuses a price in something that has gone" in
      testProblems(line(1, fixed(4)), line(2, rising(5)))(
        "Shop 7 takes item 4 for item 1, but it has gone",
        "Shop 7 takes item 5 for item 2, but it has gone"
      )

    "refuses items that were never accepted" in
      testProblems(line(9), line(1, fixed(8)))(
        "Shop 7 sells item 9, which isn't in items.json",
        "Shop 7 takes item 8, which isn't in items.json"
      )
  }
}
