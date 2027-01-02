package com.leagueplans.scraper.wiki.decoder.items

import com.leagueplans.scraper.wiki.parser.TermParser
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import zio.{Runtime, Unsafe}

final class ItemPageObjectExtractorTest extends AnyFreeSpec with Matchers with EitherValues {
  /** The versions of the items on a page, or why they couldn't be read */
  private def versions(page: String): List[Either[String, List[String]]] = {
    val terms = TermParser.parse(page).value
    Unsafe
      .unsafely(Runtime.default.unsafe.run(ItemPageObjectExtractor.extract(terms)).getOrThrowFiberFailure())
      .map(_.map(_.version.raw).left.map(_.getMessage))
  }

  "ItemPageObjectExtractor" - {
    "gives an item for each version of an infobox" in {
      versions("{{Infobox Item\n|version1 = Full\n|version2 = Empty\n|id1 = 1\n|id2 = 2\n}}") should
        contain theSameElementsAs List(Right(List("Full")), Right(List("Empty")))
    }

    "refuses versions that share a name, and reads the rest" in {
      versions(
        "{{Infobox Item\n|version1 = Full\n|version2 = Full\n|version3 = Empty\n|id1 = 1\n|id2 = 2\n|id3 = 3\n}}"
      ) should contain theSameElementsAs
        List(Left("Several item infoboxes have the same version: [Full]"), Right(List("Empty")))
    }

    "refuses items in a switch infobox that share a name" in {
      def item(id: Int) = s"{{Infobox Item\n|id = $id\n}}"
      versions(s"{{Switch infobox\n|item1 = ${item(1)}\n|text1 = Beta\n|item2 = ${item(2)}\n|text2 = Beta\n}}") shouldBe
        List(Left("Several item infoboxes have the same version: [Beta]"))
    }
  }
}
