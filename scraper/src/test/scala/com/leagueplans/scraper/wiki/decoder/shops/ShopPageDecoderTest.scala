package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.model.{MapPin, ShopPage}
import com.leagueplans.scraper.wiki.parser.TermParser
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopPageDecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  private def decode(wikitext: String): ShopPage =
    ShopPageDecoder.decode(TermParser.parse(wikitext).value)

  private def pin(x: Int, y: Int, mapID: Option[Int] = None, shopVersion: Option[String] = None): ShopPage.Pin =
    ShopPage.Pin(MapPin(x, y, plane = 0, zoom = None, mapID), shopVersion, place = None)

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

    "keeps what stock tables call the version that each map is for" in {
      decode(
        "{{Infobox NPC\n|shopversion1 = (Captured)\n|shopversion2 = (Freed)\n|map1 = {{Map|x=1111|y=1111}}\n|map2 = {{Map|x=2222|y=2222}}\n}}"
      ).pins shouldBe Vector(pin(1111, 1111, shopVersion = Some("(Captured)")), pin(2222, 2222, shopVersion = Some("(Freed)")))
    }

    "gives a map that the versions share once for each" in {
      decode("{{Infobox NPC\n|version1 = Brown\n|version2 = Black\n|map = {{Map|x=1111|y=1111}}\n}}").pins shouldBe
        Vector(pin(1111, 1111), pin(1111, 1111))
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

    "reads a shop's infobox that's inside a switch between infoboxes" in {
      decode(
        """{{Switch infobox
          ||text1 = Before the quest
          ||item1 =
          |{{Infobox Location
          ||name = Ruined inn
          ||map = {{Map|x=1111|y=1111}}
          |}}
          ||text2 = After the quest
          ||item2 =
          |{{Infobox Shop
          ||name = Inn
          ||icon = [[File:Pub icon.png]]
          ||map = {{Map|x=2222|y=2222}}
          |}}
          |}}""".stripMargin
      ) shouldBe ShopPage(Some("Pub"), Vector(pin(2222, 2222)))
    }

    "reads the tables of locations" - {
      val rows =
        """{{NPCTableHead}}
          |{{NPCLocLine
          ||name = Estate agent
          ||location = [[Varrock]]
          ||plane = 0
          ||x:3240,y:3476
          ||mtype = pin
          |}}
          |{{ObjectLocLine
          ||location = {{Floor|uk=1}} of the [[Grand Tree]]
          ||plane = 1
          ||2482,3487|2482,3488|2490,3495
          |}}
          |{{NPCTableBottom}}""".stripMargin

      "if the infobox has no map" in {
        decode(s"{{Infobox NPC\n|name = Estate agent\n|map = No\n}}\n$rows").pins shouldBe Vector(
          ShopPage.Pin(MapPin(3240, 3476, plane = 0, zoom = None, mapID = None), shopVersion = None, place = Some("Varrock")),
          ShopPage.Pin(MapPin(2482, 3488, plane = 1, zoom = None, mapID = None), shopVersion = None, place = Some("of the Grand Tree"))
        )
      }

      "but not if the infobox has one" in {
        decode(s"{{Infobox NPC\n|map = {{Map|x=1111|y=1111}}\n}}\n$rows").pins shouldBe Vector(pin(1111, 1111))
      }
    }

    "gives nothing for a page without either" in {
      decode("Just text") shouldBe ShopPage(icon = None, Vector.empty)
    }
  }
}
