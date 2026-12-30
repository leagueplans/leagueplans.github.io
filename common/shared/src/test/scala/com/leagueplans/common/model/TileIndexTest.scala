package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.syntax.EncoderOps
import io.circe.{Json, KeyDecoder, KeyEncoder}

final class TileIndexTest extends JsonSpec {
  "TileIndex" - {
    val tiles = List(
      TileKey(1, 2, 50, -51),
      TileKey(0, 1, 25, -26),
      TileKey(0, 2, 51, -53),
      TileKey(0, 2, 50, -52),
      TileKey(0, 2, 50, -51)
    )

    "encoding values to and decoding values from an expected encoding" in {
      def layer(plane: Int, zoom: Int, positions: (Int, Int)*): (String, Json) =
        KeyEncoder[TileIndex.Layer].apply(TileIndex.Layer(plane, zoom)) ->
          Json.arr(positions.map((x, y) => TileIndex.Position(x, y).asJson)*)

      testRoundTripSerialisation(
        TileIndex.of(tiles),
        Json.obj(
          "tiles" -> Json.obj(
            layer(0, 2, (50, -52), (50, -51), (51, -53)),
            layer(0, 1, (25, -26)),
            layer(1, 2, (50, -51))
          )
        )
      )
    }

    "of" - {
      "orders layers by plane, then from the most detailed zoom" in {
        TileIndex.of(tiles).tiles.keys.toList shouldBe List(
          TileIndex.Layer(0, 2),
          TileIndex.Layer(0, 1),
          TileIndex.Layer(1, 2)
        )
      }

      "orders each layer's tiles by x, then y" in {
        TileIndex.of(tiles).tiles(TileIndex.Layer(0, 2)) shouldBe List(
          TileIndex.Position(50, -52),
          TileIndex.Position(50, -51),
          TileIndex.Position(51, -53)
        )
      }
    }

    "Layer" - {
      "encoding values to and decoding values from an expected encoding" in {
        KeyEncoder[TileIndex.Layer].apply(TileIndex.Layer(1, -2)) shouldBe "1/-2"
        KeyDecoder[TileIndex.Layer].apply("1/-2") shouldBe Some(TileIndex.Layer(1, -2))
      }

      "refuses a key that isn't a plane and a zoom" in {
        KeyDecoder[TileIndex.Layer].apply("0-2") shouldBe None
      }
    }

    "Position" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(TileIndex.Position(50, -51), Json.fromString("50_-51"))

      "refuses a name that isn't an x and a y" in {
        Json.fromString("50,-51").as[TileIndex.Position].isLeft shouldBe true
      }
    }

  }
}
