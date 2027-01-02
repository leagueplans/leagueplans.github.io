package com.leagueplans.scraper.dumper.shops

import com.leagueplans.common.model.ShopOverrides

/** Reads which part of the world the wiki says a place is in, for browsing shops */
private[shops] object Regions {
  /** The regions that the wiki says a place could be in. There should only be one.
    *
    * @param raw what the wiki gives as the region. Commas separate alternatives. One that takes several
    *            regions to use joins them with "&", starting with the one it's in. */
  def listed(raw: String): List[String] =
    raw.split(',').toList.flatMap(firstIn).distinct

  private def firstIn(alternative: String): Option[String] =
    alternative
      .split("[^A-Za-z]+")
      .flatMap(word => ShopOverrides.wikiRegions.find(_.equalsIgnoreCase(word)))
      .headOption
}
