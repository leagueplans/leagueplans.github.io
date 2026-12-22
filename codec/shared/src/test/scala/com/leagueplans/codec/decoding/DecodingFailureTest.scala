package com.leagueplans.codec.decoding

import com.leagueplans.codec.{Encoding, FieldNumber}
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DecodingFailureTest extends AnyFreeSpec with Matchers with EitherValues {
  private final case class Named(name: String) derives Decoder
  private final case class Nicknamed(nickname: Option[String]) derives Decoder

  private def names(count: Int): Encoding =
    Encoding.Message(Map(FieldNumber(0) -> List.fill(count)(Encoding.Len("Bob".getBytes))))

  "DecodingFailure" - {
    "says what was wrong with some data, rather than repeating it, when" - {
      "it's of another kind" in {
        Decoder.decode[Int](names(1000)).left.value.getMessage shouldBe
          "Expected an instance of Encoding.Varint, but found Encoding.Message"
      }

      "a field has several values" in {
        Decoder.decode[Named](names(1000)).left.value.getMessage shouldBe
          "Expected one value for field \"name\" but instead found 1000"
      }

      "an optional field has several values" in {
        Decoder.decode[Nicknamed](names(1000)).left.value.getMessage shouldBe
          "Expected at most one value but instead found 1000"
      }
    }
  }
}
