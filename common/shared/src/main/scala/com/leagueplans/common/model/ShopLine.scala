package com.leagueplans.common.model

import cats.data.NonEmptyList
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

object ShopLine {
  /** Part of what something costs */
  final case class Cost(currency: ShopCurrency, amount: Int)

  object Cost {
    given Codec[Cost] = deriveCodec
  }

  /** One way to buy an item.
    *
    * @param size how many of the item each purchase gives
    * @param price what each purchase costs, which is nothing if it's free
    */
  final case class Offer(size: Int, price: List[Cost])

  object Offer {
    given Codec[Offer] = deriveCodec
  }

  enum Pricing {
    /** The price stays the same however many are bought. A shop can sell an item both singly and in
      * bundles, so there can be several offers. */
    case Fixed(offers: NonEmptyList[Offer])

    /** The price rises with each item bought, until the shop restocks. Items are sold singly.
      *
      * @param value the item's own value, which the price is worked out from
      * @param markup the price of the first item, in tenths of a percent of the value
      * @param rise how much each item bought adds to the price, in tenths of a percent of the value
      */
    case Rising(currency: ShopCurrency, value: Int, markup: Int, rise: Int)
  }

  object Pricing {
    given Codec[Pricing] = deriveCodec
  }

  given Codec[ShopLine] = deriveCodec
}

/** An item that a shop sells.
  *
  * @param stock how many purchases a full shop has, or None if it never runs out
  * @param restockTicks how many game ticks the shop takes to restock one, if that's known
  * @param modes the game modes that the item is sold in, or none if it's sold in them all
  * @param label what the wiki says about when the item is sold, if it isn't always, such as "With
  *              Barbarian Training"
  */
final case class ShopLine(
  item: Item.ID,
  pricing: ShopLine.Pricing,
  stock: Option[Int],
  restockTicks: Option[Int],
  modes: Set[ShopMode],
  label: Option[String]
)
