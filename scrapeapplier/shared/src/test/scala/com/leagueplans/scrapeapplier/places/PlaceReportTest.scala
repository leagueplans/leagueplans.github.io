package com.leagueplans.scrapeapplier.places

import com.leagueplans.common.model.{Place, PlaceScrape}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PlaceReportTest extends AnyFreeSpec with Matchers {
  private def place(name: String, x: Int): Place = Place(name, x, y = 3200, plane = 0, Place.Kind.Local)

  private def report(before: Place*)(after: Place*): String =
    PlaceReport(before.toVector, PlaceScrape(after.toVector, List.empty), problems = List.empty)

  "PlaceReport" - {
    "lists the places that are added, gone, and changed" in {
      report(place("Arena", 1), place("Cave", 2), place("Dock", 3))(
        place("Arena", 1),
        place("Arena", 4),
        place("Bank", 5),
        place("Dock", 3)
      ) shouldBe
        """## Place changes
          || Added | Gone | Changed |
          ||---|---|---|
          || 1 | 1 | 1 |
          |
          |### Gone (1)
          |
          |- `Cave`: `Local (2, 3200, 0)`
          |
          |### Changed (1)
          |
          |- `Arena`: `Local (1, 3200, 0)` → `Local (1, 3200, 0); Local (4, 3200, 0)`
          |
          |### Added (1)
          |
          |- `Bank`: `Local (5, 3200, 0)`
          |""".stripMargin.replace("\r\n", "\n")
    }

    "has only the totals if nothing changed, whatever the order" in {
      report(place("Arena", 1), place("Arena", 2))(place("Arena", 2), place("Arena", 1))
        .linesIterator.toList.last shouldBe "| 0 | 0 | 0 |"
    }

    "starts with the problems, then the pages that couldn't be read" in {
      PlaceReport(Vector(place("Cave", 2)), PlaceScrape(Vector.empty, List("Mor Ul Rek")), List("Too few"))
        .linesIterator.filter(_.startsWith("#")).toList shouldBe
        List("## Place changes", "### Problems (1)", "### Couldn't be read (1)", "### Gone (1)")
    }

    "keeps what the wiki says from adding formatting of its own" in {
      report()(place("`@someone`\n# [link](x)", 1)) should include("- `'@someone' # [link](x)`: ")
    }
  }
}
