package com.leagueplans.scraper.wiki.parser

import com.leagueplans.scraper.wiki.model.PageDescriptor
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class LinkParserTest extends AnyFreeSpec with Matchers {
  "LinkParser" - {
    "reads a link's page and text" in {
      TermParser.parse("[[Lumbridge|the castle]]") shouldBe
        Right(List(Term.Link(PageDescriptor.Name.from("Lumbridge"), "the castle")))
    }

    "uses the page's name for a link without text, or with blank text" in {
      TermParser.parse("[[Lumbridge]]") shouldBe Right(List(Term.Link(PageDescriptor.Name.from("Lumbridge"), "Lumbridge")))
      TermParser.parse("[[Category:Misthalin| ]]") shouldBe
        Right(List(Term.Link(PageDescriptor.Name.from("Category:Misthalin"), "Category:Misthalin")))
    }
  }
}
