package com.leagueplans.scrapeapplier.items

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Applies the item changeset in a game-data checkout's `tmp/dump` as far as it can be without a person, and
  * describes what it did in the checkout's `tmp/item-changes.md`.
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
    val outcome = AutomaticApplier(root)
    val report = root.resolve("tmp").resolve("item-changes.md")

    Files.write(report, outcome.report.getBytes(StandardCharsets.UTF_8))
    println(s"Wrote $report")

    if (outcome.problems.nonEmpty)
      throw IllegalStateException(outcome.problems.mkString("Nothing was applied:\n", "\n", ""))
  }
}
