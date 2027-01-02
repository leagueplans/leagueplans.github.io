package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.ShopScrape.Finding
import com.leagueplans.common.model.{AcceptedShops, Item, ShopOverrides}
import com.leagueplans.scrapeapplier.shops.ShopSamples.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopReportTest extends AnyFreeSpec with Matchers {
  private val names = Map(1 -> "Coins", 2 -> "Knife", 3 -> "Rope")
  private def name(item: Item.ID): String = names(item)

  private val before =
    AcceptedShops(
      nextID = 4,
      Vector(
        shop(1, 10, None, line(2, rising), line(3)),
        shop(2, 20, Some("East"), line(2)),
        shop(3, 30, None, line(2, fixed(250 -> 35)))
      ),
      Map.empty
    )

  private val update =
    ShopUpdate.from(
      before,
      Vector(
        scraped(10, None, line(2)).copy(kinds = List("Pubs"), omittedTrades = 2),
        scraped(20, Some("West"), line(2)),
        scraped(30, None, line(2, fixed(1 -> 35)))
      )
    )

  private val report =
    ShopReport(update, List(Finding("Places without a region", List("Nowhere"))), problems = List.empty, name)

  "ShopReport" - {
    "starts with what a person has to settle, then what's likeliest to be a mistake" in {
      report.full.linesIterator.filter(_.startsWith("#")).toList shouldBe List(
        "## Shop changes",
        "### Shops that have gone, and were kept (1)",
        "### Sold in different amounts, and held back (1)",
        "### No longer sold (1)",
        "### Prices that switched between rising with each sale and never changing (1)",
        "### Places without a region (1)",
        "### New shops (1)",
        "### Other changes to shops (1)"
      )
    }

    "puts overrides that have stopped working ahead of the changes that they may have caused" in {
      val findings = List(Finding("Places without a region", List("Nowhere")), Finding(ShopOverrides.unneeded, List("Varock: Misthalin")))
      ShopReport(update, findings, problems = List.empty, name).full.linesIterator.filter(_.startsWith("#")).slice(2, 5).toList shouldBe List(
        "### Sold in different amounts, and held back (1)",
        s"### ${ShopOverrides.unneeded} (1)",
        "### No longer sold (1)"
      )
    }

    "describes each change" in {
      def link(page: Int, label: String = ""): String =
        s"[Shop $page$label](https://oldschool.runescape.wiki/w/Shop_$page)"

      report.full.linesIterator.filter(_.startsWith("- ")).toList shouldBe List(
        s"- 2: ${link(20, " (East)")}, which may now be 4: ${link(20, " (West)")}",
        s"- ${link(30)}, `Knife`: price `35 Coins for 250` → `35 Coins`",
        s"- ${link(10)}, `Rope`: `5 Coins`",
        s"- ${link(10)}, `Knife`: price `7 Coins, rising (130% of 6, then 3% each)` → `5 Coins`",
        "- `Nowhere`",
        s"- 4: ${link(20, " (West)")}, selling 1",
        s"- ${link(10)}: kinds (empty) → `Pubs`; trades left out `0` → `2`"
      )
    }

    "can give only what's left for a person" in {
      report.leftovers.get.linesIterator.filter(_.startsWith("#")).toList shouldBe List(
        "### Shops that have gone, and were kept (1)",
        "### Sold in different amounts, and held back (1)"
      )
    }

    "leaves nothing for a person if nothing changed" in {
      val nothing = ShopUpdate(before, Vector.empty, Vector.empty, Vector.empty, Vector.empty, Vector.empty)
      val empty = ShopReport(nothing, List.empty, problems = List.empty, name)
      empty.leftovers shouldBe None
      empty.full.linesIterator.count(_.startsWith("#")) shouldBe 1
    }

    "gives the problems first" in {
      ShopReport(update, List.empty, List("Broken"), name).full should include(
        "### Problems (1)\nNothing was applied, as it would have broken saved plans.\n\n- `Broken`"
      )
    }
  }
}
