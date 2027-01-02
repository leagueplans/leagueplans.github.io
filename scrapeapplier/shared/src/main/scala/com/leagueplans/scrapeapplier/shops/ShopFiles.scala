package com.leagueplans.scrapeapplier.shops

/** Where the files that applying a scrape of the shops reads and writes are, as paths from a checkout
  * of the game-data repository. */
object ShopFiles {
  /** What the scrape found, waiting to be applied */
  val scrape: List[String] = List("tmp", "dump", "data", "shops.json")

  /** A scrape that's been applied, kept so that it can still be looked at */
  val appliedScrape: List[String] = List("tmp", "dump", "data", "shops.applied.json")

  /** The accepted shops, which the app is built from and the next scrape is compared against */
  val accepted: List[String] = List("shops", "shops.json")

  /** Corrections to what the wiki says, which each scrape makes. People write them. */
  val overrides: List[String] = List("shops", "overrides.json")

  /** What the last scrape said that a person should look at, so that the next one can say what's new */
  val findings: List[String] = List("shops", "findings.json")

  /** Describes everything that applying the scrape did */
  val report: List[String] = List("tmp", "shop-changes.md")

  /** Describes only what's left for a person, and isn't written if nothing is */
  val leftovers: List[String] = List("tmp", "shops-to-review.md")
}
