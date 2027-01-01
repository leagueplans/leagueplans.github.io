package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.ShopPricing.{Batches, Quote}
import org.scalacheck.Gen
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

final class ShopPricingTest extends AnyFreeSpec with Matchers with ScalaCheckPropertyChecks {
  private val coins = ShopCurrency.OfItem(Item.ID(1))
  private val logs = ShopCurrency.OfItem(Item.ID(2))
  private val points = ShopCurrency.Points("Slayer points")

  private def line(pricing: Pricing, stock: Option[Int]): ShopLine =
    ShopLine(Item.ID(3), pricing, stock, restockTicks = None, modes = Set.empty, label = None)

  private def rising(value: Int, markup: Int, rise: Int, stock: Int): ShopLine =
    line(Pricing.Rising(coins, value, markup, rise), Some(stock))

  private def fixed(stock: Option[Int])(offers: (Int, List[Cost])*): ShopLine =
    line(Pricing.Fixed(NonEmptyList.fromListUnsafe(offers.toList.map(Offer(_, _)))), stock)

  // Lumbridge General Store
  private val knife = rising(value = 6, markup = 1300, rise = 30, stock = 5)
  // Bob's Brilliant Axes
  private val steelAxe = rising(value = 200, markup = 1000, rise = 20, stock = 3)
  // Slayer Rewards
  private val broadBolts = fixed(stock = None)(250 -> List(Cost(points, 35)))

  private def buy(
    line: ShopLine,
    quantity: Int,
    refresh: ShopRefresh = ShopRefresh.World,
    perRefresh: Option[Int] = None,
    arrivalStock: Option[Int] = None
  ): Quote =
    ShopPricing.quote(line, quantity, perRefresh, arrivalStock, refresh)

  private def inCoins(batches: (Int, Int, Int)*): List[Batches] =
    batches.toList.map((quantity, cost, times) => Batches(quantity, Map(coins -> cost.toLong), times))

  "ShopPricing" - {
    "a price that rises" - {
      "goes up with each item bought" in {
        buy(steelAxe, 3).batches shouldBe inCoins((3, 612, 1))
      }

      "starts again in each world" in {
        val quote = buy(knife, 12)
        quote.batches shouldBe inCoins((5, 38, 2), (2, 14, 1))
        quote.total shouldBe Map(coins -> 90)
        quote.times shouldBe 3
      }

      "starts again each time the shop is opened" in {
        buy(knife, 12, ShopRefresh.Reopen) shouldBe buy(knife, 12)
      }

      "matches the wiki's own example" in {
        // 5 left of 10
        val pricing = new Pricing.Rising(coins, value = 50, markup = 1000, rise = 30)
        ShopPricing.unitPrice(pricing, alreadySold = 5) shouldBe 57
      }

      "stops at 500% of the item's value above where it started" in {
        // 100% at first, then 200% more for each: 1, 3, 5, 6, and 6 times the value
        buy(rising(value = 100, markup = 1000, rise = 2000, stock = 5), 5).total shouldBe Map(coins -> 2100)
      }

      "is at least 1, even for something worth nothing" in {
        buy(rising(value = 0, markup = 1000, rise = 30, stock = 10), 10).total shouldBe Map(coins -> 10)
      }

      "costs the same as adding up one item at a time" in {
        val inputs =
          for {
            value <- Gen.oneOf(Gen.choose(0, 50), Gen.choose(0, 10000000))
            markup <- Gen.choose(0, 3000)
            rise <- Gen.oneOf(Gen.choose(0, 100), Gen.choose(0, 6000))
            stock <- Gen.choose(1, 2000)
            arrival <- Gen.choose(1, stock)
          } yield (new Pricing.Rising(coins, value, markup, rise), stock, arrival)

        forAll(inputs, minSuccessful(500)) { case (pricing, stock, arrival) =>
          val expected = (stock - arrival).until(stock).map(ShopPricing.unitPrice(pricing, _)).sum
          buy(line(pricing, Some(stock)), arrival, arrivalStock = Some(arrival)).total shouldBe Map(coins -> expected)
        }
      }

      "can come to more than an Int holds" in {
        val quote = buy(rising(value = 64000, markup = 1000, rise = 0, stock = 10), 100000)
        quote.total shouldBe Map(coins -> 6400000000L)
      }
    }

    "a price that's fixed" - {
      "is the same for each item, whatever the stock" in {
        // A Disk of Returning from Diango
        buy(fixed(stock = Some(10))(1 -> List(Cost(coins, 21000))), 5).total shouldBe Map(coins -> 105000)
      }

      "is nothing for something free" in {
        val quote = buy(fixed(stock = None)(1 -> List.empty), 5)
        quote.batches shouldBe List(Batches(5, Map.empty, 1))
        quote.total shouldBe Map.empty
      }

      "can be several items" in {
        val basket = fixed(stock = None)(1 -> List(Cost(coins, 5000), Cost(logs, 300)))
        buy(basket, 2).total shouldBe Map(coins -> 10000, logs -> 600)
      }

      "takes the biggest bundles that fit, then smaller ones" in {
        // Wyson's woad leaves
        val leaves = fixed(stock = None)(1 -> List(Cost(coins, 15)), 2 -> List(Cost(coins, 20)))
        buy(leaves, 5).total shouldBe Map(coins -> 55)
      }

      "is the lowest of those for the same bundle" in {
        // Al Kharid's silk trader
        val silk = fixed(stock = None)(1 -> List(Cost(coins, 3)), 1 -> List(Cost(coins, 2)))
        buy(silk, 4).total shouldBe Map(coins -> 8)
      }

      "is for each bundle, not each item" in {
        buy(broadBolts, 500).total shouldBe Map(points -> 70)
      }

      "counts part of a bundle as a whole one" in {
        val bolts = fixed(stock = None)(300 -> List(Cost(points, 35)))
        buy(bolts, 500).batches shouldBe List(Batches(500, Map(points -> 70), 1))
      }
    }

    "bundles with a limited stock" - {
      val packs = fixed(stock = Some(2))(300 -> List(Cost(points, 35)))

      "are counted as bundles" in {
        buy(packs, 1500).batches shouldBe
          List(Batches(600, Map(points -> 70), 2), Batches(300, Map(points -> 35), 1))
      }

      "give fewer in the last batch if the amount isn't a whole number of them" in {
        buy(packs, 1100).batches shouldBe
          List(Batches(600, Map(points -> 70), 1), Batches(500, Map(points -> 70), 1))
      }

      "round the amount for each world down to whole ones, and at least one" in {
        val one = List(Batches(300, Map(points -> 35), 2))
        buy(packs, 600, perRefresh = Some(599)).batches shouldBe one
        buy(packs, 600, perRefresh = Some(10)).batches shouldBe one
      }
    }

    "the amount for each world" - {
      "limits what's bought in each" in {
        buy(steelAxe, 5, perRefresh = Some(2)).batches shouldBe inCoins((2, 404, 2), (1, 200, 1))
      }

      "is no more than the shop holds" in {
        buy(steelAxe, 5, perRefresh = Some(50)) shouldBe buy(steelAxe, 5)
      }
    }

    "the stock on arrival" - {
      "raises the price, and limits what's bought, in every world" in {
        buy(steelAxe, 3, arrivalStock = Some(2)).batches shouldBe inCoins((2, 412, 1), (1, 204, 1))
      }

      // A shop can hold more than usual if players sell to it, which lowers its prices. We don't
      // support that, as it would make buying more complicated for players.
      //
      // At the moment, buying as much as a full shop holds can only mean "a full shop". It's saved
      // that way, without a number, so the purchase keeps up if the shop's usual stock changes. If
      // shops could be overstocked, players would have to say whether they meant a full shop or
      // that exact number. A saved number above the usual stock would be unclear too: the shop
      // could be overstocked, or its usual stock could have been lowered since.
      "is no more than a full shop" in {
        buy(steelAxe, 5, arrivalStock = Some(50)) shouldBe buy(steelAxe, 5)
      }

      "makes no difference unless changing world restocks the shop" in {
        def test(refresh: ShopRefresh): Assertion =
          buy(steelAxe, 5, refresh, arrivalStock = Some(2)) shouldBe buy(steelAxe, 5, refresh)

        test(ShopRefresh.Reopen)
        test(ShopRefresh.Click)
      }
    }

    "where each click restocks the shop" - {
      "uses the game's buttons, from the biggest that fits" in {
        buy(knife, 12, ShopRefresh.Click).batches shouldBe inCoins((5, 38, 2), (1, 7, 2))
      }

      "a button gives what the shop holds, if that's less" in {
        val expected = inCoins((3, 612, 1), (1, 200, 2))
        buy(steelAxe, 5, ShopRefresh.Click).batches shouldBe expected
        buy(steelAxe, 5, ShopRefresh.Click, perRefresh = Some(3)).batches shouldBe expected
        // Changing world, the last two are bought together
        buy(steelAxe, 5).total shouldBe Map(coins -> 1016)
      }

      "gives no more than the player's amount" in {
        val feathers = rising(value = 2, markup = 1000, rise = 1, stock = 1000)
        buy(feathers, 28, ShopRefresh.Click, perRefresh = Some(9)).batches.map(b => (b.quantity, b.times)) shouldBe
          List((5, 5), (1, 3))
        buy(feathers, 116, ShopRefresh.Click).batches.map(b => (b.quantity, b.times)) shouldBe
          List((50, 2), (10, 1), (5, 1), (1, 1))
      }
    }

    "always gives as many as were asked for" in {
      val inputs =
        for {
          size <- Gen.oneOf(1, 5, 250)
          stock <- Gen.option(Gen.choose(1, 100))
          quantity <- Gen.choose(1, 5000)
          perRefresh <- Gen.option(Gen.choose(1, 500))
          arrival <- Gen.option(Gen.choose(1, 100))
          refresh <- Gen.oneOf(ShopRefresh.values.toList)
        } yield (fixed(stock)(size -> List(Cost(coins, 3))), quantity, refresh, perRefresh, arrival)

      forAll(inputs) { case (line, quantity, refresh, perRefresh, arrival) =>
        buy(line, quantity, refresh, perRefresh, arrival).batches.map(b => b.quantity * b.times).sum shouldBe quantity
      }
    }

    "buying nothing costs nothing" in {
      buy(knife, 0) shouldBe Quote(List.empty)
    }
  }
}
