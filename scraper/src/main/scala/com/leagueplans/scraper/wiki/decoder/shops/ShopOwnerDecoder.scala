package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.model.ShopOwner
import io.circe.{Decoder, HCursor}

object ShopOwnerDecoder {
  /** The columns that a query has to select */
  val columns: List[String] = List("page_name", "owner")

  private val link = """\[\[([^\]|#]+)""".r

  given Decoder[ShopOwner] =
    (c: HCursor) =>
      for {
        page <- c.get[String]("page_name")
        owner <- c.get[Option[String]]("owner")
      } yield ShopOwner(page, link.findAllMatchIn(owner.getOrElse("")).map(_.group(1).trim).toList)
}
