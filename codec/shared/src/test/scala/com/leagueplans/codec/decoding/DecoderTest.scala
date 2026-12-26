package com.leagueplans.codec.decoding

import com.leagueplans.codec.{BinaryString, Encoding, FieldNumber}
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  "Decoder" - {
    "limitedToDepth" - {
      // Beside each nested message are a varint, and a message with nothing nested in it
      def nested(depth: Int): Encoding =
        (1 to depth).foldLeft(Encoding.Message(Map.empty))((message, _) =>
          Encoding.Message(Map(
            FieldNumber(0) -> List(Encoding.Varint(BinaryString(1))),
            FieldNumber(1) -> List(Encoding.Message(Map.empty), message)
          ))
        )

      val decoder = Decoder[Encoding].limitedToDepth(3)

      "allows messages nested up to the limit" in {
        (0 to 3).foreach(depth => decoder.decode(nested(depth)).isRight shouldBe true)
      }

      "allows encodings that aren't messages" in {
        decoder.decode(Encoding.Varint(BinaryString(1))).isRight shouldBe true
      }

      "refuses messages nested any deeper" in {
        List(4, 5, 100000).foreach(depth =>
          decoder.decode(nested(depth)).left.value.getMessage shouldBe
            "More than 3 messages are nested inside one another"
        )
      }
    }
  }
}
