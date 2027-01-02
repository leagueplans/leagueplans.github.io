package com.leagueplans.ui.model.player.skill

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import org.scalatest.Assertion

final class LevelTest extends CodecSpec {
  "Level" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(level: Level, discriminant: Byte): Assertion =
        testRoundTripSerialisation(
          level,
          Decoder.decodeMessage,
          Array(0, discriminant, 0b1100, 0)
        )

      Level.values.zip(1 to 99).foreach((level, i) =>
        i.toString in test(level, (i - 1).toByte)
      )
    }

    "starts each level at the exp that the game's formula gives" in {
      val increases = (1 to 98).map(level => math.floor(level + 300 * math.pow(2, level / 7.0)).toInt)
      val expected = increases.scanLeft(0)(_ + _).map(total => Exp(total / 4))
      Level.values.toList.map(_.bound) shouldEqual expected.toList
    }

    "is reached with exactly the exp it starts at, and not a tenth less" in {
      Level.of(Exp(83)) shouldBe Level.L2
      Level.of(Exp.tenths(829)) shouldBe Level.L1
      Level.of(Exp.max) shouldBe Level.L99
    }
  }
}
