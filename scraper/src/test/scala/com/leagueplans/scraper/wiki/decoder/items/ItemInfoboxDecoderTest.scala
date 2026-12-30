package com.leagueplans.scraper.wiki.decoder.items

import com.leagueplans.scraper.wiki.model.ItemInfobox
import com.leagueplans.scraper.wiki.model.WikiItem.GameID
import com.leagueplans.scraper.wiki.parser.TermParser
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemInfoboxDecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  /** Decodes an infobox with the usual fields, and these */
  private def decode(fields: String*): ItemInfobox = {
    val lines = List("{{Infobox Item", "|image = [[File:Pot.png]]", "|examine = A pot.", "|stackable = No") ++ fields :+ "}}"
    val terms = TermParser.parse(lines.mkString("\n")).value
    val (_, infobox) = ItemInfoboxObjectExtractor.extract(terms).head.value
    ItemInfoboxDecoder.decode(infobox).value
  }

  "ItemInfoboxDecoder" - {
    "noteable" - {
      "is what the infobox says" in {
        decode("|noteable = Yes").noteable shouldBe true
        decode("|noteable = No").noteable shouldBe false
      }

      "is no if it's blank or missing" in {
        decode("|noteable = ").noteable shouldBe false
        decode().noteable shouldBe false
      }
    }

    "game IDs" - {
      "are all kept, with the live game's first and the lowest of each kind first" in {
        decode("|id = hist5,30,beta4,7, 12").ids shouldBe
          List(GameID.Live(7), GameID.Live(12), GameID.Live(30), GameID.Beta(4), GameID.Historic(5))
      }

      "are empty if the wiki has none" in {
        List("|id = ", "|id = N/A", "|id = undefined").foreach(decode(_).ids shouldBe empty)
        decode().ids shouldBe empty
      }
    }
  }
}
