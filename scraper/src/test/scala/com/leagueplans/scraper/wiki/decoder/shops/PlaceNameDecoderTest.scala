package com.leagueplans.scraper.wiki.decoder.shops

import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PlaceNameDecoderTest extends AnyFreeSpec with Matchers {
  private def floor(british: String, american: String): String =
    s"""<span class="floornumber"><span class="floornumber-gb">$british&nbsp;floor<sup class="floornumber-help noexcerpt">&#91;<span class="fact-text floor-convention" title="British convention">UK</span>&#93;</sup></span><span class="floornumber-us noexcerpt">$american&nbsp;floor<sup class="floornumber-help noexcerpt">&#91;<span class="fact-text floor-convention" title="US convention">US</span>&#93;</sup></span></span>"""

  private val ground = floor("ground", "1<sup class=\"floornumber-ordinal-suffix\">st</sup>")
  private val first =
    floor("1<sup class=\"floornumber-ordinal-suffix\">st</sup>", "2<sup class=\"floornumber-ordinal-suffix\">nd</sup>")

  "PlaceNameDecoder" - {
    "decoding places" - {
      def test(wikitext: String, expected: String*): Assertion = {
        val decoded = PlaceNameDecoder.decode(wikitext)
        decoded shouldBe expected.toList
        decoded.exists(PlaceNameDecoder.hasFormatting) shouldBe false
      }

      "keeps the text of links" in {
        test("South-west of [[Falador]]", "South-west of Falador")
        test("[[Shipyard (Karamja)|Karamja Shipyard]]", "Karamja Shipyard")
      }

      "puts floors last, in British numbering" in {
        test(s"$first of [[Champions' Guild]]", "Champions' Guild, floor 1")
        test(s"$ground of the [[Warriors' Guild]]", "Warriors' Guild, ground floor")
        test(s"[[White Knights' Castle]] in [[Falador]] $first", "White Knights' Castle in Falador, floor 1")
        test(s"[[Grand Tree]] ($first)", "Grand Tree, floor 1")
        test(s"[[Tree Gnome Village (location)|Tree Gnome Village]], $first", "Tree Gnome Village, floor 1")
        test(s"$first of [[Legends' Guild]] (west side)", "Legends' Guild (west side), floor 1")
      }

      "splits up a list" in {
        val bullet = "<span style=\"user-select:none;\">'''&bull;'''</span>"
        test(
          s"$bullet The $first of the [[Grand Tree]]. <br/> $bullet East of the [[Gnomeball Field]]",
          "Grand Tree, floor 1",
          "East of the Gnomeball Field"
        )
      }

      "gives nothing for an empty place" in test("")
    }
  }
}
