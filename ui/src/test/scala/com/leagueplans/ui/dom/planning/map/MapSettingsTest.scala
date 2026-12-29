package com.leagueplans.ui.dom.planning.map

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class MapSettingsTest extends AnyFreeSpec with Matchers {
  "MapSettings" - {
    "format" - {
      "writes each value in order, separated by commas" in {
        MapSettings.format(MapSettings(behind = 2, ahead = 7, longHop = 256)) shouldBe "2,7,256"
      }
    }

    "parse" - {
      "reads what format writes" in {
        val settings = MapSettings(behind = 2, ahead = 7, longHop = 256)
        MapSettings.parse(MapSettings.format(settings)) shouldBe Some(settings)
      }

      "keeps each value within its range" in {
        MapSettings.parse("-3,1000,100000") shouldBe Some(MapSettings(behind = 0, ahead = 999, longHop = 2048))
        MapSettings.parse("0,0,1") shouldBe Some(MapSettings(behind = 0, ahead = 0, longHop = 16))
      }

      "reads nothing from anything else" in {
        List("", "7,256", "2,7,x", "2,7,256,1").map(MapSettings.parse) shouldBe List(None, None, None, None)
      }
    }
  }
}
