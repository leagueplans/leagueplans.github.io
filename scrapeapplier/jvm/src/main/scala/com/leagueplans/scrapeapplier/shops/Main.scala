package com.leagueplans.scrapeapplier.shops

import java.nio.file.Path

/** Applies the scrape of the shops in a game-data checkout's `tmp/dump`, and describes what it did in
  * the checkout's `tmp/shop-changes.md`.
  *
  * Takes the path to the checkout. The items have to be up to date, as shops refer to them.
  */
object Main {
  def main(args: Array[String]): Unit = {
    val root =
      args match {
        case Array(checkout) => Path.of(checkout)
        case _ => throw IllegalArgumentException("Give the path to a checkout of the game-data repository, and nothing else")
      }
    val problems = ShopApplier(root)
    println(s"Wrote ${ShopFiles.report.foldLeft(root)(_.resolve(_))}")

    if (problems.nonEmpty)
      throw IllegalStateException(problems.mkString("No shops were changed:\n", "\n", ""))
  }
}
