package com.leagueplans.scraper.dumper.shops

/** Which of the wiki's maps to use for shopkeepers who move, such as after a quest. Their infobox has a
  * version for each place, and nothing on the page says which of them the shop is open in. */
private[shops] object ShopMaps {
  /** The name of the infobox's version to use, by the title of the shopkeeper's page */
  val versions: Map[String, String] =
    Map(
      "Eblis" -> "After Quest",
      "Klank" -> "Normal",
      "Nigel" -> "Normal",
      "Rupert the Beard" -> "Freed",
      "Sergeant Hudson" -> "Post Quest"
    )
}
