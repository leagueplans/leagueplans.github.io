package com.leagueplans.common.model

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

/** What a shop takes as payment */
enum ShopCurrency {
  /** An item that the player hands over, such as coins or tokkul */
  case OfItem(item: Item.ID)
  /** A count that the game keeps for the player, such as Slayer points, by its name on the wiki */
  case Points(name: String)
}

object ShopCurrency {
  given Codec[ShopCurrency] = deriveCodec
}
