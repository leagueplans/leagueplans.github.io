package com.leagueplans.scrapeapplier.places

import java.nio.file.Path

/** Applies the scrape of the wiki's places in a game-data checkout's `tmp/dump`, and describes what it
  * did in the checkout's `tmp/place-changes.md`.
  *
  * Takes the path to the checkout.
  */
object Main {
  def main(args: Array[String]): Unit = {
    val root =
      args match {
        case Array(checkout) => Path.of(checkout)
        case _ => throw IllegalArgumentException("Give the path to a checkout of the game-data repository, and nothing else")
      }
    val problems = PlaceApplier(root)
    println(s"Wrote ${PlaceFiles.report.foldLeft(root)(_.resolve(_))}")

    if (problems.nonEmpty)
      throw IllegalStateException(problems.mkString("No places were changed:\n", "\n", ""))
  }
}
