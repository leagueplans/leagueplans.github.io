package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class WikiPlacesTest extends AnyFreeSpec with Matchers {
  "WikiPlaces" - {
    "merge" - {
      "adds the wiki's places that the game has no place by the same name for" in {
        val game = Vector(Place("Rimmington's Mine", 2977, 3240, 0, Place.Kind.Local))
        val wiki = Vector(
          Place("Rimmingtons mine", 2980, 3240, 0, Place.Kind.Local),
          Place("Chambers of Xeric", 1245, 3557, 0, Place.Kind.Local)
        )
        WikiPlaces.merge(game, wiki) shouldBe game :+ wiki(1)
      }

      "keeps each of the wiki's points for one name" in {
        val wiki = Vector(Place("1v1 Arena", 2783, 5919, 0, Place.Kind.Local), Place("1v1 Arena", 3231, 5854, 0, Place.Kind.Local))
        WikiPlaces.merge(Vector.empty, wiki) shouldBe wiki
      }
    }
  }
}
