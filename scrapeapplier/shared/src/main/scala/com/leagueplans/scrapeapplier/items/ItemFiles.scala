package com.leagueplans.scrapeapplier.items

/** Where the files that a review reads and writes are, as paths from the project's root. */
object ItemFiles {
  private val dump = List("tmp", "dump")
  private val images = List("dynamic", "assets", "images", "items")

  /** What the scrape found, waiting to be reviewed */
  val changeset: List[String] = dump ++ List("data", "changeset.json")

  /** A changeset that's been applied, kept so that it can still be looked at */
  val appliedChangeset: List[String] = dump ++ List("data", "changeset.applied.json")

  val dumpImages: List[String] = dump ++ images

  /** The accepted item data, which the next scrape is compared against */
  val accepted: List[String] = List("data", "items.json")

  val appItems: List[String] = List("ui", "src", "main", "web", "data", "items.json")
  val appRetiredItems: List[String] = List("ui", "src", "main", "web", "data", "retiredItems.json")
  val appImages: List[String] = List("ui", "src", "main", "web") ++ images
}
