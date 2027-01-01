package com.leagueplans.scraper.wiki.decoder

import com.leagueplans.scraper.wiki.decoder.TermOps.*
import com.leagueplans.scraper.wiki.parser.{Term, TermParser}
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class TermOpsTest extends AnyFreeSpec with Matchers with EitherValues {
  private def simplify(raw: String): List[Term] =
    TermParser.parse(raw).value.collapse(_.simplifiedText)

  "TermOps" - {
    "simplifying text" - {
      "puts spaces only where the page has them" in {
        simplify("[[Burn]]ed a [[log]] ([[oak]]), or two [[log]]s") shouldBe
          List(Term.Unstructured("Burned a log (oak), or two logs"))
      }

      "leaves one space where a template that isn't shown had one on each side" in {
        simplify("It's {{sic}} broken {{sic}}") shouldBe List(Term.Unstructured("It's broken"))
      }

      "keeps two spaces that the page has itself" in {
        simplify("Crispy.  Too [[crispy]].") shouldBe List(Term.Unstructured("Crispy.  Too crispy."))
      }

      "puts each item of a list on its own line" in {
        simplify("Kill: {{*}} a goblin\n{{*}}a cow") shouldBe List(Term.Unstructured("Kill:\n- a goblin\n- a cow"))
      }
    }
  }
}
