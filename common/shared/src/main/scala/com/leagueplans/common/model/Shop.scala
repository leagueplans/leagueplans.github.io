package com.leagueplans.common.model

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import io.circe.generic.semiauto.deriveCodec
import io.circe.{Codec, Decoder as JsonDecoder, Encoder as JsonEncoder}

object Shop {
  opaque type ID <: Int = Int

  object ID {
    inline def apply(id: Int): ID = id

    given Ordering[ID] = Ordering.Int
    given JsonEncoder[ID] = JsonEncoder.encodeInt
    given JsonDecoder[ID] = JsonDecoder.decodeInt
    given Encoder[ID] = Encoder.unsignedIntEncoder
    given Decoder[ID] = Decoder.unsignedIntDecoder
  }

  /** A point on the game's map */
  final case class Point(x: Int, y: Int, plane: Int)

  object Point {
    given Codec[Point] = deriveCodec
  }

  /** Somewhere that the shop can be found
    *
    * @param region the part of the world it's in, for browsing, if that's known
    * @param point where it is on the map, if that's known
    */
  final case class Location(name: String, region: Option[String], point: Option[Point])

  object Location {
    given Codec[Location] = deriveCodec
  }

  given Codec[Shop] = deriveCodec
}

/** One of a shop's stock tables.
  *
  * Most shops have one. Some have several, such as one with lower prices for players who wear
  * Karamja gloves. Each of those is a [[Shop]] with an ID of its own, and they share a page.
  *
  * @param pageID the ID of the shop's wiki page
  * @param name the name of the shop's wiki page
  * @param label what tells the stock table apart from others on the page, if it needs it
  * @param kinds what sort of shop it is, for browsing, such as "Archery"
  * @param omittedTrades how many of the shop's trades aren't in [[lines]], as they aren't purchases
  */
final case class Shop(
  id: Shop.ID,
  pageID: Int,
  name: String,
  label: Option[String],
  kinds: List[String],
  locations: List[Shop.Location],
  omittedTrades: Int,
  lines: Vector[ShopLine]
)
