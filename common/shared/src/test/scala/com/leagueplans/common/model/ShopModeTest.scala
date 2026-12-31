package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

final class ShopModeTest extends JsonSpec {
  "ShopMode" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(mode: ShopMode, label: String): Assertion =
        testRoundTripSerialisation(mode, Json.fromString(label))

      "TwistedLeague" in test(ShopMode.TwistedLeague, "Twisted League")
      "TrailblazerLeague" in test(ShopMode.TrailblazerLeague, "Trailblazer League")
      "ShatteredRelicsLeague" in test(ShopMode.ShatteredRelicsLeague, "Shattered Relics League")
      "TrailblazerReloadedLeague" in test(ShopMode.TrailblazerReloadedLeague, "Trailblazer Reloaded League")
      "RagingEchoesLeague" in test(ShopMode.RagingEchoesLeague, "Raging Echoes League")
      "DemonicPactsLeague" in test(ShopMode.DemonicPactsLeague, "Demonic Pacts League")
      "GridMaster" in test(ShopMode.GridMaster, "Grid Master")
      "Deadman" in test(ShopMode.Deadman, "Deadman Mode")
    }

    "refuses an unknown mode" in {
      Json.fromString("Karamja gloves").as[ShopMode].isLeft shouldBe true
    }
  }
}
