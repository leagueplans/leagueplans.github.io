package com.leagueplans.scraper.wiki.model

/** A shop's page, and the titles of the pages of whoever runs it */
final case class ShopOwner(page: String, owners: List[String])
