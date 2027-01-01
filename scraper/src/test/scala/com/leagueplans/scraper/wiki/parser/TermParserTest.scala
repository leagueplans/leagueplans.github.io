package com.leagueplans.scraper.wiki.parser

import com.leagueplans.scraper.wiki.model.PageDescriptor
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class TermParserTest extends AnyFreeSpec with Matchers with EitherValues {
  private def parse(raw: String): List[Term] =
    TermParser.parse(raw).value

  private def parseParams(raw: String): Map[String, List[Term]] =
    parse(raw) match {
      case List(template: Term.Template) => template.objectsInOrder.head.namedParams
      case other => fail(s"Expected a single template, but found $other")
    }

  private def text(raw: String): Term =
    Term.Unstructured(raw)

  private def link(page: String): Term =
    Term.Link(PageDescriptor.Name.from(page), page)

  "TermParser" - {
    "whitespace" - {
      "is kept between text and what's next to it" in {
        parse("a [[b]] c [[d]]s") shouldBe List(text("a "), link("b"), text(" c "), link("d"), text("s"))
      }

      "is kept between two links" in {
        parse("[[a]] [[b]]\n[[c]]") shouldBe List(link("a"), text(" "), link("b"), text("\n"), link("c"))
      }

      "is kept in a link's text" in {
        parse("[[a| b ]]") shouldBe List(Term.Link(PageDescriptor.Name.from("a"), " b "))
      }

      "is removed from the ends of a parameter's value" in {
        parseParams("{{Infobox Item\n| name =  Abyssal whip \n|image = \n[[a]] \n}}") shouldBe
          Map("name" -> List(text("Abyssal whip")), "image" -> List(link("a")))
      }

      "is removed from the ends of a header" in {
        parse("== Easy ==\ntext") shouldBe List(Term.Header("Easy", 2), text("\ntext"))
      }
    }

    "void templates" - {
      "are removed from a parameter's value" in {
        parseParams("{{Infobox Item\n|id1 = beta31659{{^|alpha=31071}}\n|value = 100\n}}") shouldBe
          Map("id" -> List(text("beta31659")), "value" -> List(text("100")))
      }

      "are removed by either name" in {
        List("{{^|b}}", "{{Void|b}}", "{{void|b}}", "{{ ^ | b }}", "{{^}}").foreach(template =>
          withClue(template)(parse(s"a$template") shouldBe List(text("a")))
        )
      }

      "leave the text on either side as one term, with its whitespace" in {
        parse("one {{^|x}}two{{^|x}}three") shouldBe List(text("one twothree"))
      }

      "leave one space if they had one on each side" in {
        parse("one {{^|x}} {{^|x}} two  three") shouldBe List(text("one two  three"))
      }

      "are removed along with the templates inside them" in {
        parse("a{{^|b {{c|{{d}}}} e}}f{{^|g}}") shouldBe List(text("af"))
      }

      "leave a parameter that holds nothing else undefined" in {
        parseParams("{{Infobox Item|id = {{^|unknown}} |value = 1}}") shouldBe Map("value" -> List(text("1")))
      }
    }

    "comments" - {
      "are removed from text, which stays as one term with its whitespace" in {
        parse("one <!-- x -->two<!-- x -->three") shouldBe List(text("one twothree"))
        parse("one <!-- x --> two") shouldBe List(text("one two"))
      }

      "can hold anything, over several lines" in {
        parse("a<!-- {{b|c}} [[d\n== e == }} ]] | <!-- -->f") shouldBe List(text("af"))
      }

      "are removed from a parameter's value" in {
        parseParams("{{Infobox Item\n|id = 12196 <!--Most likely this rather than 12192-->\n|value = 1\n}}") shouldBe
          Map("id" -> List(text("12196")), "value" -> List(text("1")))
      }

      "leave a parameter that holds nothing else undefined" in {
        parseParams("{{Infobox Item|bankable = <!-- if not no, remove this -->|value = 1}}") shouldBe
          Map("value" -> List(text("1")))
      }

      "are ignored around the names of templates and parameters" in {
        List(
          "{{<!-- x -->Infobox Item|id1 = 5}}",
          "{{Infobox Item<!-- x -->\n|id1 = 5}}",
          "{{Infobox Item|<!-- x --> id1 = 5}}",
          "{{Infobox Item|id1 <!-- x --> = 5}}",
          "{{Infobox Item|id1 = <!-- x --> <!-- y --> 5}}"
        ).foreach(raw =>
          withClue(raw) {
            parse(raw) should matchPattern { case List(t: Term.Template) if t.name == "Infobox Item" => }
            parseParams(raw) shouldBe Map("id" -> List(text("5")))
          }
        )
      }

      "fail the page if they're inside a name, rather than lose what it names" in {
        TermParser.parse("{{Infobox <!-- x -->Item|id = 5}}").isLeft shouldBe true
      }

      "are removed from links and headers" in {
        parse("[[a<!-- x -->|b<!-- ]] -->c]]") shouldBe List(Term.Link(PageDescriptor.Name.from("a"), "bc"))
        parse("[[a<!-- x -->]]") shouldBe List(link("a"))
        parse("==<!-- x -->Easy<!-- == -->==") shouldBe List(Term.Header("Easy", 2))
      }

      "run to the end of the page if they're never closed" in {
        parse("a<!-- b {{c}}") shouldBe List(text("a"))
      }
    }

    "keeps templates whose names only start like the void template's" in {
      parse("{{Voidwaker|a}}") should matchPattern { case List(t: Term.Template) if t.name == "Voidwaker" => }
    }
  }
}
