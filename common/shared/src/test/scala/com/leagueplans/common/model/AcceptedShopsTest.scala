package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class AcceptedShopsTest extends JsonSpec {
  private def shop(id: Int): Shop =
    Shop(Shop.ID(id), pageID = id * 10, s"Shop $id", None, List.empty, List.empty, 0, Vector.empty)

  "AcceptedShops" - {
    "encoding values to and decoding values from an expected encoding" in
      testRoundTripSerialisation(
        AcceptedShops(
          nextID = 5,
          Vector(shop(1), shop(4)),
          retired = Map(Shop.ID(2) -> Some(Shop.ID(1)), Shop.ID(3) -> None)
        ),
        Json.obj(
          "nextID" -> Json.fromInt(5),
          "shops" -> Json.arr(shop(1).asJson, shop(4).asJson),
          "retired" -> Json.arr(
            Json.arr(Json.fromInt(2), Json.fromInt(1)),
            Json.arr(Json.fromInt(3), Json.Null)
          )
        )
      )

    "encodes shops in order of ID" in {
      AcceptedShops(5, Vector(shop(4), shop(1)), Map.empty).asJson shouldBe
        AcceptedShops(5, Vector(shop(1), shop(4)), Map.empty).asJson
    }
  }
}
