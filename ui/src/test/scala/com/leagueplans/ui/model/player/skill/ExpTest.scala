package com.leagueplans.ui.model.player.skill

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import org.scalatest.Assertion

final class ExpTest extends CodecSpec {
  "Exp" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(exp: Exp, expectedEncoding: Array[Byte]): Assertion =
        testRoundTripSerialisation(exp, Decoder.decodeVarint, expectedEncoding)

      "0 XP" in test(Exp(0), Array(0))
      "XP with a decimal factor" in test(Exp(4.7), Array(0b1011110))
      "Max XP" in test(Exp(200000000), Array(-0b10000000, -0b110000, -0b1010100, -0b1101, 0b1110))
    }

    "is shown with a decimal only when it isn't a whole number" in {
      List(Exp(0), Exp(1250), Exp(37.5), Exp.tenths(12345678)).map(_.toString) shouldBe List("0", "1,250", "37.5", "1,234,567.8")
    }
  }
}
