package com.leagueplans.scrapeapplier.places

/** Where the files that applying a scrape of the wiki's places reads and writes are, as paths from a
  * checkout of the game-data repository. */
object PlaceFiles {
  /** What the scrape found, waiting to be applied */
  val scrape: List[String] = List("tmp", "dump", "data", "wikiPlaces.json")

  /** A scrape that's been applied, kept so that it can still be looked at */
  val appliedScrape: List[String] = List("tmp", "dump", "data", "wikiPlaces.applied.json")

  /** The accepted places, which the app is built from and the next scrape is compared against */
  val accepted: List[String] = List("places", "places.json")

  /** Describes everything that applying the scrape did */
  val report: List[String] = List("tmp", "place-changes.md")
}
