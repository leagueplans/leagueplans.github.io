package com.leagueplans.planformat

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

// Reading is covered by the tests of what uses it: the app's PlanFileReader, and shareworker's ShareService
final class ByteStreamTest extends AnyFreeSpec with Matchers {
  "ByteStream" - {
    "isGzip" - {
      "is true for bytes that open with the gzip magic number" in {
        ByteStream.isGzip(Array(0x1f.toByte, 0x8b.toByte, 8)) shouldBe true
        ByteStream.isGzip(Array(0x1f.toByte, 0x8b.toByte)) shouldBe true
      }

      "is false for anything else" in {
        ByteStream.isGzip(Array.empty) shouldBe false
        ByteStream.isGzip(Array(0x1f.toByte)) shouldBe false
        ByteStream.isGzip(Array(0x8b.toByte, 0x1f.toByte)) shouldBe false
        ByteStream.isGzip("plan".getBytes) shouldBe false
      }
    }
  }
}
