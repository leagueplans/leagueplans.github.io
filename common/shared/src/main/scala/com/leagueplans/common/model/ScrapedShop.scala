package com.leagueplans.common.model

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

object ScrapedShop {
  given Codec[ScrapedShop] = deriveCodec
}

/** A shop as scraped from the wiki, before we assign it one of our own IDs. It's a [[Shop]] in
  * every other way. */
final case class ScrapedShop(
  pageID: Int,
  name: String,
  label: Option[String],
  kinds: List[String],
  locations: List[Shop.Location],
  omittedTrades: Int,
  lines: Vector[ShopLine]
) {
  def toShop(id: Shop.ID): Shop =
    Shop(id, pageID, name, label, kinds, locations, omittedTrades, lines)
}
