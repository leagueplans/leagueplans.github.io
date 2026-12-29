package com.leagueplans.common.model

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

object ShopScrape {
  /** Things of one sort that a person should look at */
  final case class Finding(title: String, entries: List[String])

  object Finding {
    given Codec[Finding] = deriveCodec
  }

  given Codec[ShopScrape] = deriveCodec
}

/** Every shop on the wiki, and what a person should know about how they were read */
final case class ShopScrape(shops: Vector[ScrapedShop], findings: List[ShopScrape.Finding])
