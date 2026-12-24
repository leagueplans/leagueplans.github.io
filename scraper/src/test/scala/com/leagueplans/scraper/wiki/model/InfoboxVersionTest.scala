package com.leagueplans.scraper.wiki.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

final class InfoboxVersionTest extends JsonSpec {
  "InfoboxVersion" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(raw: String*): Assertion =
        testRoundTripSerialisation(InfoboxVersion(raw.toList), Json.arr(raw.map(Json.fromString)*))

      "without a version" in test()
      "with one version" in test("Normal")
      "with several versions" in test("Normal", "Broken")
    }
  }
}
