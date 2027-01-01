package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.model.{MapPin, ShopPage}
import com.leagueplans.scraper.wiki.parser.TermParser
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopPageDecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  private def decode(wikitext: String): ShopPage =
    ShopPageDecoder.decode(TermParser.parse(wikitext).value)

  private def pin(x: Int, y: Int, mapID: Option[Int] = None, version: Option[String] = None): ShopPage.Pin =
    ShopPage.Pin(MapPin(x, y, plane = 0, zoom = None, mapID), version)

  "ShopPageDecoder" - {
    "reads the icon and the map" in {
      decode(
        "{{Infobox Shop\n|name = Alwyn\n|icon = [[File:Clothes shop icon.png]]\n|map = {{Map|x=3219|y=6057|mapID=29}}\n}}"
      ) shouldBe ShopPage(Some("Clothes shop"), Vector(pin(3219, 6057, Some(29))))
    }

    "reads several maps in order" in {
      val maps = (1 to 12).map(n => s"|map$n = {{Map|x=${3000 + n}|y=3000}}\n").reverse.mkString
      decode(s"{{Infobox Shop\n|name = Shop\n$maps}}").pins shouldBe (1 to 12).map(n => pin(3000 + n, 3000)).toVector
    }

    "keeps the version that each map is for" in {
      decode(
        "{{Infobox NPC\n|version1 = Captured\n|version2 = Freed\n|map1 = {{Map|x=1111|y=1111}}\n|map2 = {{Map|x=2222|y=2222}}\n}}"
      ).pins shouldBe Vector(pin(1111, 1111, version = Some("Captured")), pin(2222, 2222, version = Some("Freed")))
    }

    "gives a map that the versions share once for each" in {
      decode("{{Infobox NPC\n|version1 = Brown\n|version2 = Black\n|map = {{Map|x=1111|y=1111}}\n}}").pins shouldBe
        Vector(pin(1111, 1111, version = Some("Brown")), pin(1111, 1111, version = Some("Black")))
    }

    "prefers a shop's own infobox to its owner's" in {
      decode(
        "{{Infobox NPC\n|name = Bob\n|map = {{Map|x=1111|y=1111}}\n}}\n{{Infobox Shop\n|name = Bob's\n|map = {{Map|x=2222|y=2222}}\n}}"
      ).pins shouldBe Vector(pin(2222, 2222))
    }

    "uses the owner's infobox if that's all there is" in {
      decode("{{Infobox NPC\n|name = Alain\n|map = {{Map|x=2933|y=3440}}\n}}") shouldBe
        ShopPage(icon = None, Vector(pin(2933, 3440)))
    }

    "gives nothing for a page without either" in {
      decode("Just text") shouldBe ShopPage(icon = None, Vector.empty)
    }
  }
}
