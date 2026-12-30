package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import com.leagueplans.common.model.Place.Kind
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PlaceMatcherTest extends AnyFreeSpec with Matchers {
  "PlaceMatcher" - {
    "forgives typos" in {
      val places = Vector(place("Lumbridge", Kind.Town), place("Varrock", Kind.Town))
      names(PlaceMatcher(places)("lumbrige", limit = 10)) shouldBe Vector("Lumbridge")
    }

    "leaves out names that are only a little alike" in {
      val places = Vector(place("Lumbridge", Kind.Town), place("Burthorpe", Kind.Town), place("Tutorial Island", Kind.Town))
      names(PlaceMatcher(places)("lumbrige", limit = 10)) shouldBe Vector("Lumbridge")
      names(PlaceMatcher(places)("tumbrydge", limit = 10)) shouldBe Vector.empty
    }

    "finds a word at the end of a long name" in {
      val places = Vector(place("The Node Junction of the Old Mining Tunnels", Kind.Local))
      names(PlaceMatcher(places)("tunnels", limit = 10)).size shouldBe 1
    }

    "puts an exact name first" in {
      val places = Vector(place("Varrock Palace", Kind.Kingdom), place("Varrock", Kind.Town))
      names(PlaceMatcher(places)("varrock", limit = 10)) shouldBe Vector("Varrock", "Varrock Palace")
    }

    "puts a match at the start of a name before one further in" in {
      val places = Vector(place("Old Lumbridge Yard", Kind.Local), place("Lumbridge Swamp", Kind.Local))
      names(PlaceMatcher(places)("lumbridge", limit = 10)) shouldBe Vector("Lumbridge Swamp", "Old Lumbridge Yard")
    }

    "puts bigger places first among equally good matches" in {
      val places = Vector(place("Dungeon", Kind.Local), place("Dungeon", Kind.Map), place("Dungeon", Kind.Town))
      PlaceMatcher(places)("dungeon", limit = 10).map(_.kind) shouldBe Vector(Kind.Town, Kind.Map, Kind.Local)
    }

    "ignores case, apostrophes and extra spaces" in {
      val places = Vector(place("Port Phasmatys", Kind.Town), place("Lumbridge", Kind.Town), place("Rimmington's Mine", Kind.Local))
      names(PlaceMatcher(places)("  PORT   phas", limit = 10)) shouldBe Vector("Port Phasmatys")
      names(PlaceMatcher(places)("rimmingtons", limit = 10)) shouldBe Vector("Rimmington's Mine")
    }

    "keeps every place with a repeated name" in {
      val places = Vector(place("Dungeon", Kind.Map), place("Dungeon", Kind.Map))
      PlaceMatcher(places)("dungeon", limit = 10).size shouldBe 2
    }

    "stops at the limit" in {
      val places = (1 to 20).map(i => place(s"Place $i", Kind.Local)).toVector
      PlaceMatcher(places)("place", limit = 8).size shouldBe 8
    }

    "goes by the start of a long text" in {
      val places = Vector(place("Lumbridge", Kind.Town), place("Clan Wars Challenge Area - Free-For-All Dangerous", Kind.Local))
      names(PlaceMatcher(places)("clan wars challenge area - free-for-all dangerous", limit = 10)).size shouldBe 1
      names(PlaceMatcher(places)("clan wars challenge area - free-" + "x" * 5000, limit = 10)).size shouldBe 1
    }

    "finds nothing for an empty query" in {
      PlaceMatcher(Vector(place("Lumbridge", Kind.Town)))("  ", limit = 10) shouldBe Vector.empty
    }
  }

  private def place(name: String, kind: Kind): Place =
    Place(name, 3200, 3200, 0, kind)

  private def names(places: Vector[Place]): Vector[String] =
    places.map(_.name)
}
