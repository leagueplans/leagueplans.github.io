package com.leagueplans.scrapeapplier.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AutomaticReviewReportTest extends AnyFreeSpec with Matchers {
  private def key(pageID: Int): InfoboxKey = InfoboxKey(pageID, List.empty)

  private def item(name: String, gameID: Option[Int] = None): ItemData =
    ItemData(
      gameID = gameID,
      name = name,
      examine = s"It's a $name.",
      images = NonEmptyList.of(ItemData.Image(Item.Image.Bin(1), "png", "aaa", "0123abcd")),
      bankable = Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private def report(changeset: ItemChangeset, problems: List[String] = List.empty): String = {
    val baseline = (changeset.removed ++ changeset.modified.map(m => m.key -> m.original)).toVector
    val idMap =
      IDMap(baseline.zipWithIndex.map { case ((key, _), i) => key -> Item.ID(10 + i) }.toMap, 10 + baseline.size)
    val review = AutomaticReview.from(changeset, baseline)
    val resolution = OutputResolver.resolve(review.changeset, idMap, baseline, Map.empty, review.decisions)
    val preview = ApplyPreview.from(review.changeset, idMap, baseline, review.decisions, resolution)
    AutomaticReviewReport.format(review, preview.copy(problems = problems))
  }

  "AutomaticReviewReport" - {
    "says what was applied, and what was left for a person" in {
      val changeset =
        ItemChangeset.empty.copy(
          added =
            List(
              key(20) -> item("Wooden pail", Some(100)),
              key(21) -> item("Spade"),
              key(22) -> item("Chisel", Some(300))
            ),
          removed = List(key(1) -> item("Bucket", Some(100)), key(2) -> item("Spade", Some(200))),
          modified =
            List(ItemChangeset.Modified(key(3), item("Rake"), item("Rake").copy(gameID = Some(400), stackable = true)))
        )

      report(changeset) shouldBe
        """## Item changes
          || Added | Moved | Changed | Redrawn icons | Left for a person |
          ||---|---|---|---|---|
          || 1 | 1 | 1 | 0 | 2 |
          |
          |### Removed from the wiki, and kept (1)
          |It isn't certain what became of these, so they were left as they were. Settle them in the review tool.
          |
          |- [Spade](https://oldschool.runescape.wiki/w/Spade)
          |
          |### Additions held back (1)
          |These are new, but may be an item that was kept, that couldn't be read, or whose page was reused, under a new page. They weren't added.
          |
          |- [Spade](https://oldschool.runescape.wiki/w/Spade), which may be [Spade](https://oldschool.runescape.wiki/w/Spade)
          |
          |### Moved to a new page (1)
          |Each keeps its ID, so check that both names are for the same item.
          |
          |- 10: [Bucket](https://oldschool.runescape.wiki/w/Bucket) → [Wooden pail](https://oldschool.runescape.wiki/w/Wooden_pail)
          |
          |### Added (1)
          |
          |- 13: [Chisel](https://oldschool.runescape.wiki/w/Chisel)
          |
          |### Changed (1)
          |
          |- [Rake](https://oldschool.runescape.wiki/w/Rake): game ID `none` → `400`; stackable `no` → `yes`
          |""".stripMargin.replace("\r\n", "\n")
    }

    "warns of what the scrape missed" in {
      val result =
        report(
          ItemChangeset.empty.copy(
            withheld = List(key(1) -> item("Bucket")),
            failedRequests = List("GET https://example.com")
          )
        )

      result should include("### Failed requests (1)")
      result should include("- `GET https://example.com`")
      result should include("### Couldn't be read (1)")
      result should include("- [Bucket](https://oldschool.runescape.wiki/w/Bucket)")
    }

    "lists what was held back because a request failed" in {
      report(
        ItemChangeset.empty.copy(
          added = List(key(20) -> item("Chisel", Some(300))),
          failedRequests = List("GET https://example.com")
        )
      ) should include(
        """### Additions held back (1)
          |These are new, but weren't added, as some requests failed. The next scrape reports them again.
          |
          |- [Chisel](https://oldschool.runescape.wiki/w/Chisel)
          |""".stripMargin.replace("\r\n", "\n")
      )
    }

    "names the item that couldn't be read, when an addition was held back for it" in {
      report(
        ItemChangeset.empty.copy(
          added = List(key(20) -> item("Wooden pail", Some(100))),
          withheld = List(key(1) -> item("Bucket", Some(100)))
        )
      ) should include(
        "- [Wooden pail](https://oldschool.runescape.wiki/w/Wooden_pail), which may be " +
          "[Bucket](https://oldschool.runescape.wiki/w/Bucket)\n"
      )
    }

    "lists the changes that were held back because a page was reused, apart from the accepted ones" in {
      val result =
        report(
          ItemChangeset.empty.copy(
            added = List(key(20) -> item("Bucket", Some(100))),
            modified =
              List(ItemChangeset.Modified(key(1), item("Bucket", Some(100)), item("Bucket", Some(300))))
          )
        )

      result should include("| 0 | 0 | 0 | 0 | 2 |")
      result should include("### Additions held back (1)")
      result should include(", which may be [Bucket](https://oldschool.runescape.wiki/w/Bucket)\n")
      result should include("### Modifications held back (1)")
      result should include("- [Bucket](https://oldschool.runescape.wiki/w/Bucket): game ID `100` → `300`\n")
      result should not include "### Changed"
    }

    "names the page that couldn't be read, when a change was held back for it" in {
      report(
        ItemChangeset.empty.copy(
          modified = List(ItemChangeset.Modified(key(1), item("Bucket", Some(100)), item("Chisel", Some(300)))),
          unreadablePages = List(ItemChangeset.UnreadablePage(20, "Bucket"), ItemChangeset.UnreadablePage(21, "Grapevine"))
        )
      ) should include("game ID `100` → `300`. It may have moved to the page `Bucket`, which couldn't be read\n")
    }

    "says that nothing was applied when there were problems" in {
      val result = report(ItemChangeset.empty, problems = List("Item 1 would change"))
      result should include("Nothing was applied")
      result should include("- `Item 1 would change`")
    }

    "links to the version of an item's infobox, where its page has several" in {
      val changeset =
        ItemChangeset.empty.copy(added =
          List(InfoboxKey(1, List("Item", "Orion (robed)")) -> item("Orion"), key(2) -> item("What's that?"))
        )

      val result = report(changeset)
      result should include(
        "[Orion (Item, Orion (robed))](https://oldschool.runescape.wiki/w/Orion#Orion_%28robed%29)"
      )
      result should include("[What's that?](https://oldschool.runescape.wiki/w/What's_that%3F)")
    }

    "shows the wiki's text without letting it add links or formatting" in {
      val added = key(1) -> item("*a*\n\n# [b](c)")
      val modified =
        ItemChangeset.Modified(key(2), item("Rake"), item("Rake").copy(examine = "`@someone`\n\n# [b](c)"))

      val result = report(ItemChangeset.empty.copy(added = List(added), modified = List(modified)))
      result should include("[\\*a\\* \\# \\[b\\](c)](https://oldschool.runescape.wiki/w/%2Aa%2A%0A%0A%23_%5Bb%5D%28c%29)\n")
      result should include("→ `'@someone' # [b](c)`\n")
    }

    "lists only so many items, and counts the rest" in {
      val result =
        report(ItemChangeset.empty.copy(added = (1 to 103).map(n => key(n) -> item(s"Item $n")).toList))

      result should include("### Added (103)")
      result.linesIterator.count(_.startsWith("- ")) shouldBe 101
      result should endWith("- and 3 more\n")
    }
  }
}
