package com.leagueplans.scraper.wiki.http.response

import io.circe.{Decoder, HCursor}

/** A page in the response to a query that only asks about titles. A title with no page
  * comes back without an ID.
  */
private[http] final case class TitlePage(title: String, pageID: Option[Int])

private[http] object TitlePage {
  given Decoder[TitlePage] =
    (c: HCursor) =>
      for {
        title <- c.get[String]("title")
        pageID <- c.get[Option[Int]]("pageid")
      } yield TitlePage(title, pageID)
}
