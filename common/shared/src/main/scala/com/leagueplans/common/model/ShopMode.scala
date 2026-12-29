package com.leagueplans.common.model

import io.circe.{Decoder, Encoder}

/** The game modes that the wiki can limit a shop's stock to.
  *
  * @param wikiLabel how the wiki labels a stock table that only the mode has
  */
enum ShopMode(val wikiLabel: String) {
  case TwistedLeague extends ShopMode("Twisted League")
  case TrailblazerLeague extends ShopMode("Trailblazer League")
  case ShatteredRelicsLeague extends ShopMode("Shattered Relics League")
  case TrailblazerReloadedLeague extends ShopMode("Trailblazer Reloaded League")
  case RagingEchoesLeague extends ShopMode("Raging Echoes League")
  case DemonicPactsLeague extends ShopMode("Demonic Pacts League")
  case GridMaster extends ShopMode("Grid Master")
  case Deadman extends ShopMode("Deadman Mode")
}

object ShopMode {
  private val byLabel: Map[String, ShopMode] =
    values.map(mode => mode.wikiLabel -> mode).toMap

  given Encoder[ShopMode] = Encoder[String].contramap(_.wikiLabel)
  given Decoder[ShopMode] = Decoder[String].emap(label =>
    byLabel.get(label).toRight(s"Unknown game mode: [$label]")
  )
}
