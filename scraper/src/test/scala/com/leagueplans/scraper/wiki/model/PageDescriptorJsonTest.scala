package com.leagueplans.scraper.wiki.model

import com.leagueplans.common.JsonSpec
import io.circe.Json

final class PageDescriptorJsonTest extends JsonSpec {
  "PageDescriptor" - {
    "ID" - {
      "encoding values to and decoding values from an expected encoding" in {
        // IDs only ever come from the wiki, so decoding is the only way to make one
        val id = Json.fromInt(259573).as[PageDescriptor.ID].value
        (id: Int) shouldBe 259573
        testRoundTripSerialisation(id, Json.fromInt(259573))
      }
    }
  }
}
