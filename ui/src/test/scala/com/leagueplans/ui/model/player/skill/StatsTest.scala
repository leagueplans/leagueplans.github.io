package com.leagueplans.ui.model.player.skill

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.Skill
import org.scalatest.Assertion

final class StatsTest extends CodecSpec {
  "Stats" - {
    final case class Wrapper(s: Stats)
    given Encoder[Wrapper] = Encoder.derived
    given Decoder[Wrapper] = Decoder.derived

    val rangedEnc = Encoder.encode(Skill.Ranged).getBytes
    val farmingEnc = Encoder.encode(Skill.Farming).getBytes

    val exp1 = Exp(737627)
    val exp1Enc = Encoder.encode(exp1).getBytes

    val exp2 = Exp(18247.6)
    val exp2Enc = Encoder.encode(exp2).getBytes

    "encoding values to and decoding values from an expected encoding" - {
      def test(skills: Map[Skill, Exp], expectedEncoding: Array[Byte]): Assertion =
        testRoundTripSerialisation(
          Wrapper(Stats(skills)),
          Decoder.decodeMessage,
          expectedEncoding
        )

      "An empty map" in test(Map.empty, Array.empty)

      "A single stat map" in test(
        Map(Skill.Ranged -> exp1),
        Array[Byte](0b100, 0b1011, 0b100, 0b100) ++ rangedEnc ++
          Array[Byte](0b1000) ++ exp1Enc
      )

      "A multi-stat map" in test(
        Map(Skill.Ranged -> exp1, Skill.Farming -> exp2),
        Array[Byte](0b100, 0b1011, 0b100, 0b100) ++ rangedEnc ++
          Array[Byte](0b1000) ++ exp1Enc ++
          Array[Byte](0b100, 0b1010, 0b100, 0b100) ++ farmingEnc ++
          Array[Byte](0b1000) ++ exp2Enc
      )
    }

    "working out the combat level" - {
      def test(expected: Double)(levels: (Skill, Int)*): Assertion =
        Stats(levels.map((skill, level) => skill -> Level(level).bound)*).combatLevel shouldEqual (expected +- 0.0001)

      "of a new account" in test(3.4)(Skill.Hitpoints -> 10)

      "of a maxed account" in test(126.1)(Skill.combats.toList.map(_ -> 99)*)

      "rounds down half of the prayer level" in {
        test(3.65)(Skill.Hitpoints -> 10, Skill.Prayer -> 3): Unit
        test(3.9)(Skill.Hitpoints -> 10, Skill.Prayer -> 4)
      }

      // One and a half times 75 is 112.5, which would give 40.0625
      "rounds down one and a half times the ranged level" in
        test(39.9)(Skill.Hitpoints -> 13, Skill.Ranged -> 75)

      "rounds down one and a half times the magic level" in
        test(39.9)(Skill.Hitpoints -> 13, Skill.Magic -> 75)
    }
  }
}
