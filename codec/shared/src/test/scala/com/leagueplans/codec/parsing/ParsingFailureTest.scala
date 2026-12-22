package com.leagueplans.codec.parsing

import com.leagueplans.codec.Discriminant
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ParsingFailureTest extends AnyFreeSpec with Matchers {
  "ParsingFailure" - {
    "says how many bytes there were, rather than what they were" in {
      val cause = ParsingFailure.Cause.NotEnoughBytesRemaining(50, Discriminant.Len)
      ParsingFailure(position = 7, cause, Array.fill(100000)(1)).getMessage shouldBe
        "Parsing failed at position 7 of 100000 bytes: Fewer than 50 bytes available for Len"
    }

    "says how long a number was that's too big to be a length or a field number" in {
      val binary = "1" * 100000
      ParsingFailure.Cause.FailedToParseFieldNumber(binary).description shouldBe "Could not parse field number, which has 100000 bits"
      ParsingFailure.Cause.FailedToParseLength(binary, Discriminant.Len).description shouldBe
        "Could not parse length of Len, which has 100000 bits"
    }
  }
}
