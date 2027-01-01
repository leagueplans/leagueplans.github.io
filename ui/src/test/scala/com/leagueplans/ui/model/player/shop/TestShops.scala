package com.leagueplans.ui.model.player.shop

import cats.data.NonEmptyList
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.{InfoboxKey, Item, Shop, ShopCurrency, ShopLine, ShopMode, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.player.item.BankSpace

/** A shop for specs to buy from, and what it sells */
object TestShops {
  private def item(id: Item.ID, name: String, stackable: Boolean): Item =
    Item(
      id,
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable,
      noteable = !stackable,
      equipmentType = None,
      infobox = InfoboxKey(id, List.empty)
    )

  private def line(item: Item, pricing: Pricing, stock: Option[Int], modes: ShopMode*): ShopLine =
    ShopLine(item.id, pricing, stock, restockTicks = None, modes.toSet, label = None)

  private def fixed(size: Int, price: Cost*): Pricing =
    Pricing.Fixed(NonEmptyList.one(Offer(size, price.toList)))

  val coins: Item = item(BankSpace.coins, "Coins", stackable = true)
  private val inCoins: ShopCurrency = ShopCurrency.OfItem(coins.id)
  /** 5 cost 38 coins, and 2 cost 14 */
  val knife: Item = item(Item.ID(900001), "Knife", stackable = false)
  /** 100 for 5 coins */
  val feather: Item = item(Item.ID(900002), "Feather", stackable = true)
  val bark: Item = item(Item.ID(900003), "Bark", stackable = true)
  /** 2 bark and 10 coins each */
  val basket: Item = item(Item.ID(900004), "Log basket", stackable = false)
  /** 5 points each */
  val helmet: Item = item(Item.ID(900005), "Helmet", stackable = false)
  /** Only in Deadman, for 1 coin */
  val skull: Item = item(Item.ID(900006), "Skull", stackable = false)
  /** 3 coins, or 1 in Grid Master */
  val rope: Item = item(Item.ID(900007), "Rope", stackable = false)
  /** Not sold */
  val logs: Item = item(Item.ID(900008), "Logs", stackable = false)

  val items: Set[Item] = Set(coins, knife, feather, bark, basket, helmet, skull, rope, logs)

  val shop: Shop =
    Shop(
      Shop.ID(1),
      pageID = 1,
      "Bob's Bits",
      label = None,
      kinds = List.empty,
      locations = List.empty,
      omittedTrades = 0,
      Vector(
        line(knife, Pricing.Rising(inCoins, value = 6, markup = 1300, rise = 30), stock = Some(5)),
        line(feather, fixed(100, Cost(inCoins, 5)), stock = None),
        line(basket, fixed(1, Cost(ShopCurrency.OfItem(bark.id), 2), Cost(inCoins, 10)), stock = None),
        line(helmet, fixed(1, Cost(ShopCurrency.Points("Slayer points"), 5)), stock = None),
        line(skull, fixed(1, Cost(inCoins, 1)), stock = None, ShopMode.Deadman),
        line(rope, fixed(1, Cost(inCoins, 3)), stock = None),
        line(rope, fixed(1, Cost(inCoins, 1)), stock = None, ShopMode.GridMaster)
      )
    )

  /** The ID of a shop that [[shop]] replaced */
  val replaced: Shop.ID = Shop.ID(2)
  val gone: Shop.ID = Shop.ID(3)

  val shops: Shops = Shops(List(shop), Map(replaced -> shop.id))

  val purchases: Purchases = Purchases(shops, ShopRefresh.World, mode = None)

  /** The same shop, where a knife costs 300 logs instead */
  val purchasesForLogs: Purchases = {
    val knives = line(knife, fixed(1, Cost(ShopCurrency.OfItem(logs.id), 300)), stock = None)
    purchases.copy(shops = Shops(List(shop.copy(lines = Vector(knives))), Map.empty))
  }

  def buy(item: Item, quantity: Int): BuyFromShop =
    BuyFromShop(shop.id, item.id, quantity, perRefresh = None, arrivalStock = None)
}
