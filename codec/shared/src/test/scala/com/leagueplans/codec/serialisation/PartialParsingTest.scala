package com.leagueplans.codec.serialisation

import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.codec.parsing.{Parser, ParsingFailure, WellFormedCheck}
import com.leagueplans.codec.{Discriminant, Encoding, FieldNumber}
import org.scalacheck.{Arbitrary, Gen}
import org.scalactic.anyvals.PosZInt
import org.scalatest.Assertion

final class PartialParsingTest extends SerialisationSpec {
  override implicit val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 200, sizeRange = PosZInt(10))

  private val messageGen: Gen[Encoding.Message] =
    Generators.messageGenerator(depth = 3)

  /** The bytes of messages, with one of them changed, or some missing from the end */
  private val damagedGen: Gen[Array[Byte]] =
    for {
      bytes <- messageGen.map(_.getBytes).suchThat(_.nonEmpty)
      index <- Gen.choose(0, bytes.length - 1)
      damaged <- Gen.oneOf(
        Arbitrary.arbByte.arbitrary.map(bytes.updated(index, _)),
        Gen.const(bytes.take(index))
      )
    } yield damaged

  "Parser" - {
    "validateMessage" - {
      "should accept what parseMessage accepts, and otherwise fail as it does" - {
        // The check is compared as well, since validateMessage parses whatever the check turns down, which
        // would hide it being too strict
        def test(bytes: Array[Byte]): Assertion = {
          val parsed = Parser.parseMessage(bytes)
          withClue(s"${parsed.fold(_.getMessage, _ => "Parsed")}:")(WellFormedCheck(bytes) shouldEqual parsed.isRight)
          (Parser.validateMessage(bytes), parsed) match {
            case (Left(validation), Left(parsing)) => validation shouldEqual parsing
            case (validation, _) => validation.isRight shouldEqual parsed.isRight
          }
        }

        "for messages" in forAll(messageGen)(message => test(message.getBytes))
        "for damaged messages" in forAll(damagedGen)(test)
        "for random bytes" in forAll(Arbitrary.arbContainer[Array, Byte].arbitrary)(test)
        "for tags and lengths" - {
          // Four bytes follow each, to be the value of the field, and zeros can pad a varint
          def field(tag: Long, length: Long, padding: Int): Array[Byte] =
            varint(tag, padding) ++ varint(length, padding) ++ Array[Byte](0, 0, 0, 0)

          def varint(value: Long, padding: Int): Array[Byte] = {
            val bytes = Encoder.encode(value)(using Encoder.unsignedLongEncoder).getBytes
            if (padding == 0) bytes
            else (bytes.init :+ (bytes.last | 0x80).toByte) ++ Array.fill(padding - 1)(0x80.toByte) :+ 0
          }

          val largestTag = Int.MaxValue.toLong << 3
          for {
            (tagName, tag) <- List("small" -> 0L, "largest" -> largestTag, "too large" -> (1L << 34), "negative" -> (-1L << 3))
            discriminant <- 0 to 7
            (lengthName, length) <- List("right" -> 4L, "one too many" -> 5L, "large" -> (1L << 31), "huge" -> (1L << 56), "negative" -> -1L)
            padding <- List(0, 1, 12)
          } s"a $tagName tag with discriminant $discriminant, and a $lengthName length, padded by $padding" in
            test(field(tag | discriminant, length, padding))
        }

        "for messages nested deeply enough to overflow the stack, were it recursive" in
          test(Generators.nestedMessages(100000))
        "for a malformed message inside many others" in
          test(Generators.nestedMessages(100000, innermost = Array(0x7)))
      }
    }

    "parseField" - {
      "should give the values that parseMessage does" in
        forAll(messageGen) { message =>
          val bytes = message.getBytes
          val expected = Parser.parseMessage(bytes).value
          // As well as the message's own fields, one that it's unlikely to have
          (FieldNumber(0) +: message.value.keys.toList).foreach { fieldNumber =>
            val values = Parser.parseField(bytes, fieldNumber).value
            Encoding.Message(Map(fieldNumber -> values)) shouldEqual
              Encoding.Message(Map(fieldNumber -> expected.get(fieldNumber)))
          }
        }

      "shouldn't look inside the other fields" in {
        // Field 0 holds a message with a tag and nothing after it. Field 1 holds a varint.
        val bytes = Array[Byte](0x4, 0x1, 0x0, 0x8, 0x1)
        Parser.parseField(bytes, FieldNumber(1)).value should have size 1
        Parser.parseField(bytes, FieldNumber(0)).left.value.cause shouldEqual
          ParsingFailure.Cause.VarintMissingTerminalByte
      }

      "should fail if another field runs past the end" in {
        // Field 0 claims to be 5 bytes long
        val bytes = Array[Byte](0x4, 0x5, 0x0)
        Parser.parseField(bytes, FieldNumber(1)).left.value.cause shouldEqual
          ParsingFailure.Cause.NotEnoughBytesRemaining(5, Discriminant.Message)
      }
    }
  }
}
