package com.leagueplans.scraper.wiki.model

/** One of the wiki's recipes, as far as trades with a shop go
  *
  * @param facilities where it's made, which can be a shop or its owner
  * @param item the title of the page of what it makes, or of a redirect to it
  * @param quantity how many it makes, if the wiki gives a plain number
  * @param materials what it takes, and how many if the wiki gives a plain number
  */
final case class ShopTrade(
  facilities: List[String],
  item: String,
  quantity: Option[Int],
  materials: List[(String, Option[Int])]
)
