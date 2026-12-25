package com.leagueplans.scraper.wiki.scraper

import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.wiki.model.PageDescriptor
import com.leagueplans.scraper.wiki.scraper.ItemsScraper.Mode
import org.scalatest.TryValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemsScraperTest extends AnyFreeSpec with Matchers with TryValues {
  private def parse(args: (String, String)*) =
    Mode.parse(CommandLineArgs(args.toMap))

  "ItemsScraper" - {
    "choosing what to scrape" - {
      "takes the pages that are named" in {
        parse("pages" -> "Coins|Bronze axe").success.value shouldBe
          Mode.Pages(Vector("Coins", "Bronze axe").map(PageDescriptor.Name.Other.apply))
      }

      "takes every item only when asked to" in {
        parse("full" -> "true").success.value shouldBe Mode.All
      }

      "refuses when nothing says what to scrape" in {
        parse().failure.exception.getMessage should include("full=true")
        parse("full" -> "false").failure.exception.getMessage should include("full=true")
      }

      "refuses named pages along with every item" in {
        parse("pages" -> "Coins", "full" -> "true").failure.exception.getMessage should include("not both")
      }

      "refuses a value that isn't true or false" in {
        parse("full" -> "yes").failure.exception.getMessage should include("[full]")
      }
    }
  }
}
