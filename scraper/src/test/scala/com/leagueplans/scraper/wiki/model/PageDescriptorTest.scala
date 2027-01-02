package com.leagueplans.scraper.wiki.model

import com.leagueplans.scraper.wiki.model.PageDescriptor.Name
import com.leagueplans.scraper.wiki.parser.{Term, TermParser}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PageDescriptorTest extends AnyFreeSpec with Matchers {
  "PageDescriptor" - {
    "reads a page's name by its namespace, whatever its case" in {
      Name.from("Logs") shouldBe Name.Other("Logs")
      Name.from("Category:Interface items") shouldBe Name.Category("Interface items")
      Name.from("template:Infobox Item") shouldBe Name.Template("Infobox Item")
      Name.from("FIle:Logs.png") shouldBe Name.File("Logs", "png")
      Name.from("Deadman: Armageddon") shouldBe Name.Other("Deadman: Armageddon")
    }

    "takes a file's extension from after its last dot" in {
      Name.from("File:Dr. Jekyll.v2.png") shouldBe Name.File("Dr. Jekyll.v2", "png")
    }

    "reads a link to a file without an extension as leading to no file" in {
      Name.from("File:Logs") shouldBe Name.Other("File:Logs")
      TermParser.parse("[[File:Logs]]") shouldBe Right(List(Term.Link(Name.Other("File:Logs"), "File:Logs")))
    }
  }
}
