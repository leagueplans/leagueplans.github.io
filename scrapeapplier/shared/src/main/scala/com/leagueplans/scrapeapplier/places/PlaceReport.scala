package com.leagueplans.scrapeapplier.places

import com.leagueplans.common.model.{Place, PlaceScrape}
import com.leagueplans.scrapeapplier.ReportMarkdown.{code, section, wikiLink}

/** Describes what applying a scrape of the wiki's places did in Markdown, for whoever decides whether
  * to accept it. Places have no IDs, so they're compared by name, which several can share. */
object PlaceReport {
  def apply(accepted: Vector[Place], scrape: PlaceScrape, problems: List[String]): String = {
    val before = accepted.groupBy(_.name)
    val after = scrape.places.groupBy(_.name)
    val added = (after -- before.keys).toList.sortBy(_._1)
    val gone = (before -- after.keys).toList.sortBy(_._1)
    val changed =
      before.toList.sortBy(_._1).flatMap((name, old) =>
        after.get(name).filter(_.toSet != old.toSet).map(now => (name, old, now))
      )

    // Not a multi-line string, which would have whatever line endings Git checked this file out with
    val summary =
      List(
        "## Place changes",
        "| Added | Gone | Changed |",
        "|---|---|---|",
        s"| ${added.size} | ${gone.size} | ${changed.size} |"
      ).mkString("\n")

    List(
      Some(summary),
      section("Problems", "Nothing was applied.", problems.map(code)),
      section(
        "Couldn't be read",
        "Any places from these pages are missing, so check what's listed as gone or changed.",
        scrape.unreadablePages.map(page => wikiLink(page, page))
      ),
      section("Gone", "", gone.map((name, places) => s"${code(name)}: ${describe(places)}")),
      section("Changed", "", changed.map((name, old, now) => s"${code(name)}: ${describe(old)} → ${describe(now)}")),
      section("Added", "", added.map((name, places) => s"${code(name)}: ${describe(places)}"))
    ).flatten.mkString("", "\n\n", "\n")
  }

  private def describe(places: Vector[Place]): String =
    code(places.map(place => s"${place.kind} (${place.x}, ${place.y}, ${place.plane})").mkString("; "))
}
