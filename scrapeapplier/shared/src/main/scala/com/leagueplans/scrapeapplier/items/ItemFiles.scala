package com.leagueplans.scrapeapplier.items

/** Where the files that a review reads and writes are, as paths from a checkout of the
  * game-data repository. */
object ItemFiles {
  private val dump = List("tmp", "dump")

  /** What the scrape found, waiting to be reviewed */
  val changeset: List[String] = dump ++ List("data", "changeset.json")

  /** A changeset that's been applied, kept so that it can still be looked at */
  val appliedChangeset: List[String] = dump ++ List("data", "changeset.applied.json")

  val dumpImages: List[String] = dump ++ List("dynamic", "assets", "images", "items")

  /** The accepted item data, which the app is built from and the next scrape is compared against */
  val accepted: List[String] = List("items", "items.json")

  /** Holds a directory of icons for each item, named by its ID */
  val icons: List[String] = List("items", "icons")
}
