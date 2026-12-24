package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class GamePlacesTest extends AnyFreeSpec with Matchers {
  "GamePlaces" - {
    "read" - {
      val lumbridge = Place("Lumbridge", 3222, 3218, 0, Place.Kind.Town)

      "skips a place of a kind it doesn't know, and keeps the rest" in {
        val unknown = lumbridge.asJson.mapObject(_.add("kind", Json.fromString("not a kind")))
        GamePlaces.read(Json.arr(unknown, lumbridge.asJson)) shouldBe Some(Vector(lumbridge))
      }

      "gives nothing when the file isn't a list" in {
        GamePlaces.read(Json.obj()) shouldBe None
      }
    }
  }
}
