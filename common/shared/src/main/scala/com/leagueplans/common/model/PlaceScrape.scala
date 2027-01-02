package com.leagueplans.common.model

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

object PlaceScrape {
  given Codec[PlaceScrape] = deriveCodec
}

/** Every place on the wiki's location, activity and shop pages.
  *
  * @param unreadablePages the names of the pages that couldn't be read, whose places are missing
  */
final case class PlaceScrape(places: Vector[Place], unreadablePages: List[String])
