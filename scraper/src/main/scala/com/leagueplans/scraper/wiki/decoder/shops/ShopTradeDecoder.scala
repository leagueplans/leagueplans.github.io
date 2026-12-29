package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.model.ShopTrade
import io.circe.{ACursor, Decoder, DecodingFailure, HCursor, parser}

object ShopTradeDecoder {
  /** The columns that a query has to select */
  val columns: List[String] = List("page_name", "uses_facility", "production_json")

  private given materialDecoder: Decoder[(String, Option[Int])] =
    (c: HCursor) =>
      for {
        name <- c.get[String]("name")
      } yield (name, quantityIn(c))

  given Decoder[ShopTrade] =
    (c: HCursor) =>
      for {
        facilities <- c.get[Option[List[String]]]("uses_facility")
        raw <- c.get[String]("production_json")
        json <- parser.parse(raw).left.map(error => DecodingFailure(error.message, c.history))
        output = json.hcursor.downField("output")
        page <- c.get[String]("page_name")
        // The output is empty text, rather than an object, for something that makes nothing
        name = output.get[String]("name").toOption
        materials <- json.hcursor.get[Option[List[(String, Option[Int])]]]("materials")
      } yield ShopTrade(
        facilities.getOrElse(List.empty),
        name.getOrElse(page),
        quantityIn(output),
        materials.getOrElse(List.empty)
      )

  /** Most quantities are written as text, but some are numbers */
  private def quantityIn(cursor: ACursor): Option[Int] =
    cursor.get[Int]("quantity").toOption.orElse(
      cursor.get[String]("quantity").toOption.flatMap(_.replace(",", "").trim.toIntOption)
    )
}
