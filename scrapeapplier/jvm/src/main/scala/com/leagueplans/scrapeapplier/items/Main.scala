package com.leagueplans.scrapeapplier.items

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Applies the item changeset in `tmp/dump` as far as it can be without a person, and describes
  * what it did in `tmp/item-changes.md`.
  *
  * Takes the project's root, which is the working directory if it's left out.
  */
object Main {
  def main(args: Array[String]): Unit = {
    val root = Path.of(args.headOption.getOrElse("."))
    val outcome = AutomaticApplier(root)
    val report = root.resolve("tmp").resolve("item-changes.md")

    Files.write(report, outcome.report.getBytes(StandardCharsets.UTF_8))
    println(s"Wrote $report")

    if (outcome.problems.nonEmpty)
      throw IllegalStateException(outcome.problems.mkString("Nothing was applied:\n", "\n", ""))
  }
}
