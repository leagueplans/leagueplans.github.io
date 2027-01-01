package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.model.StorelineRow
import com.leagueplans.scraper.wiki.model.StorelineRow.Stock
import io.circe.{Decoder, DecodingFailure, HCursor, Json, parser}

object StorelineRowDecoder {
  /** The columns that a query has to select */
  val columns: List[String] = List(
    "page_name",
    "sold_item",
    "store_sell_price",
    "store_currency",
    "store_sell_multiplier",
    "store_delta",
    "store_stock",
    "restock_time",
    "store_notes",
    "sold_item_json"
  )

  /** What the wiki gives as the price of something that a shop doesn't sell */
  private val noPrice = BigDecimal(10000000000L)

  /** What's left in a Bucket field of a footnote or the like, which the wiki's parser marks this way */
  private val stripMarker = "\u007f.*?\u007f".r

  given Decoder[StorelineRow] =
    (c: HCursor) =>
      for {
        page <- c.get[String]("page_name")
        item <- c.get[String]("sold_item")
        rawPrice <- number(c, "store_sell_price")
        currency <- text(c, "store_currency")
        markup <- number(c, "store_sell_multiplier").flatMap(toInt(c, _))
        rise <- number(c, "store_delta").flatMap(toInt(c, _))
        price <- if (rawPrice >= noPrice) Right(None) else toInt(c, rawPrice).map(Some(_))
        stock <- text(c, "store_stock")
        restock <- text(c, "restock_time")
        label <- text(c, "store_notes")
        extra <- c.get[String]("sold_item_json").flatMap(json =>
          parser.parse(json).left.map(error => DecodingFailure(error.message, c.history))
        )
        displayName <- text(extra.hcursor, "Display name")
        places <- strings(extra, "Location")
        regions <- strings(extra, "LeagueRegion")
        shopVersions <- strings(extra, "Shop version")
      } yield StorelineRow(
        page,
        item,
        displayName,
        Some(label.stripPrefix("(").stripSuffix(")").trim).filter(_.nonEmpty),
        price,
        currency,
        markup,
        rise,
        toStock(stock),
        restock.toIntOption.filter(_ > 0),
        places.zipAll(regions, "", ""),
        shopVersions
      )

  private def toStock(raw: String): Stock =
    raw match {
      case "∞" => Stock.Unlimited
      case number => number.toIntOption.fold(Stock.Unstated)(Stock.Limited(_))
    }

  private def toInt(c: HCursor, number: BigDecimal): Decoder.Result[Int] =
    Either.cond(number.isValidInt, number.toInt, DecodingFailure(s"[$number] isn't a whole number", c.history))

  private def number(c: HCursor, field: String): Decoder.Result[BigDecimal] =
    text(c, field).flatMap(raw =>
      Decoder.decodeBigDecimal.decodeJson(Json.fromString(raw)).left.map(_ =>
        DecodingFailure(s"[$field] isn't a number: [$raw]", c.history)
      )
    )

  private def text(c: HCursor, field: String): Decoder.Result[String] =
    c.get[Option[String]](field).map(raw => stripMarker.replaceAllIn(raw.getOrElse(""), "").trim)

  /** A field that's a list for a shop in several places, and otherwise on its own */
  private def strings(json: Json, field: String): Decoder.Result[List[String]] =
    json.hcursor.downField(field).focus match {
      case None | Some(Json.Null) => Right(List.empty)
      case Some(value) if value.isArray => value.as[List[String]]
      case Some(value) => value.as[String].map(List(_))
    }
}
