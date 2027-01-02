package com.leagueplans.scraper.wiki.decoder.places

import com.leagueplans.common.model.GameMap.{Piece, Point}
import com.leagueplans.common.model.{GameMap, Place}
import com.leagueplans.scraper.maps.MapSheets
import com.leagueplans.scraper.wiki.model.PageDescriptor
import com.leagueplans.scraper.wiki.parser.TermParser
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class WikiPlaceDecoderTest extends AnyFreeSpec with Matchers {
  private val sheets =
    MapSheets(List(GameMap(
      6,
      "Dwarven Mines",
      surface = false,
      Point(6, 0, 0, 0),
      squares = List(Piece(3712, 5632, 0, 1, 3072, 9664)),
      zones = List.empty
    )))

  "WikiPlaceDecoder" - {
    "reads a point, and its zoom as how big the place is" in {
      decode("Chambers of Xeric", "{{Infobox Location\n|name = Chambers of Xeric\n|map = {{Map|name=Chambers of Xeric|1245,3557|zoom=2}}\n}}") shouldBe
        List(Place("Chambers of Xeric", 1245, 3557, 0, Place.Kind.Local))
    }

    "prefers the map's x and y, and reads its plane" in {
      decode("Champions' Guild", "{{Infobox Location\n|map = {{Map|name=Champions' Guild|x=3191|y=3357|plane=1|zoom=1|2000,2000}}\n}}") shouldBe
        List(Place("Champions' Guild", 3191, 3357, 1, Place.Kind.Town))
    }

    "takes the middle of a polygon" in {
      decode("Ranging Guild", "{{Infobox Location\n|map = {{Map|name=Ranging Guild|zoom=1|mtype=polygon|2651,3411|2686,3446}}\n}}") shouldBe
        List(Place("Ranging Guild", 2668, 3428, 0, Place.Kind.Town))
    }

    "reads points written with colons, but not a radius" in {
      decode("Port Khazard mine", "{{Infobox Location\n|map = {{Map|name=Port Khazard mine|mtype:square,2641:3151,r:4|mtype:square,2655:3171,r:4}}\n}}") shouldBe
        List(Place("Port Khazard mine", 2648, 3161, 0, Place.Kind.Local))
    }

    "gives a place for each version's point, once each" in {
      val text = "{{Infobox Activity\n|name = Pest Control\n|map1 = {{Map|2657,2639}}\n|map2 = {{Map|1000,1000|zoom=0}}\n|map3 = {{Map|2657,2639}}\n}}"
      decode("Pest Control", text) shouldBe List(
        Place("Pest Control", 1000, 1000, 0, Place.Kind.Kingdom),
        Place("Pest Control", 2657, 2639, 0, Place.Kind.Local)
      )
    }

    "reads a shop's map" in {
      decode("Varrock Swordshop", "{{Infobox Shop\n|name = Varrock Swordshop\n|map = {{Map|3206,3399}}\n}}") shouldBe
        List(Place("Varrock Swordshop", 3206, 3399, 0, Place.Kind.Local))
    }

    "gives a point on one of the game's sheets as where it is in the world" in {
      decode("Motherlode Mine", "{{Infobox Location\n|name = Motherlode Mine\n|map = {{Map|x=3116|y=9698|mapID=6}}\n}}") shouldBe
        List(Place("Motherlode Mine", 3756, 5666, 0, Place.Kind.Local))
      decode("Nowhere", "{{Infobox Location\n|map = {{Map|x=1000|y=1000|mapID=6}}\n}}") shouldBe List.empty
    }

    "names a place without a name after its page, without what's in brackets" in {
      decode("Prifddinas (location)", "{{Infobox Location\n|map = {{Map|x=3263|y=6083}}\n}}").map(_.name) shouldBe List("Prifddinas")
    }

    "gives nothing for a map that's only a picture, or another infobox" in {
      decode("Lumbridge Swamp Caves", "{{Infobox Location\n|map = [[File:Lumbridge Swamp Caves map.png|300px]]\n}}") shouldBe List.empty
      decode("Bucket", "{{Infobox Item\n|map = {{Map|3200,3200}}\n}}") shouldBe List.empty
    }
  }

  private def decode(page: String, text: String): List[Place] =
    WikiPlaceDecoder.decode(PageDescriptor.Name.Other(page), TermParser.parse(text).toOption.get, sheets)
}
