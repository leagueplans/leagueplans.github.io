package com.leagueplans.codec.parsing

import com.leagueplans.codec.*
import com.leagueplans.codec.parsing.ParsingFailure.Cause

import java.nio.{ByteBuffer, ByteOrder}
import scala.annotation.tailrec

object Parser {
  def parseVarint(bytes: Array[Byte]): Either[ParsingFailure, Encoding.Varint] =
    ensureFullParse(Discriminant.Varint, parseVarint)(bytes)

  def parseI64(bytes: Array[Byte]): Either[ParsingFailure, Encoding.I64] =
    ensureFullParse(Discriminant.I64, parseI64)(bytes)

  def parseI32(bytes: Array[Byte]): Either[ParsingFailure, Encoding.I32] =
    ensureFullParse(Discriminant.I32, parseI32)(bytes)

  private def ensureFullParse[T](
    discriminant: Discriminant,
    parse: ParserInput => Either[ParsingFailure, T]
  ): Array[Byte] => Either[ParsingFailure, T] =
    bytes => {
      val input = ParserInput(bytes)
      parse(input).flatMap(t =>
        input.scoped(
          Either.cond(
            input.fullyParsed,
            t,
            Cause.IncompleteParse(discriminant)
          )
        )
      )
    }
    
  def parseLen(bytes: Array[Byte]): Either[ParsingFailure, Encoding.Len] =
    Right(Encoding.Len(bytes))
    
  def parseMessage(bytes: Array[Byte]): Either[ParsingFailure, Encoding.Message] =
    parseMessageHelper(ParserInput(bytes))

  /** Checks that `bytes` would parse as a message, without the cost of building its encoding. Fails
    * exactly when [[parseMessage]] would, with the same failure.
    */
  def validateMessage(bytes: Array[Byte]): Either[ParsingFailure, Unit] =
    if (WellFormedCheck(bytes)) Right(())
    else parseMessage(bytes).map(_ => ()) // To find out what's wrong with it

  /** Parses the values of one of a message's fields. The other fields are skipped, so this doesn't
    * notice if what's in them is malformed.
    */
  def parseField(bytes: Array[Byte], fieldNumber: FieldNumber): Either[ParsingFailure, List[Encoding]] =
    parseFieldReversed(ParserInput(bytes), fieldNumber, acc = List.empty).map(_.reverse)

  private def parseVarint(input: ParserInput): Either[ParsingFailure, Encoding.Varint] =
    input.scoped(
      readVarint(input).map(raw => Encoding.Varint(toBinaryString(input, raw)))
    )

  /** A varint's value, if it fits in 64 bits. Varints can be arbitrarily long, so
    * `fitsInLong` is false when the value had to be truncated.
    */
  private final class RawVarint(val value: Long, val fitsInLong: Boolean, val start: Int)

  private def readVarint(input: ParserInput)(using input.Scope): Either[Cause, RawVarint] = {
    val start = input.currentPosition
    var value = 0L
    var fitsInLong = true
    var shift = 0
    var terminated = false

    var b = input.nextByte()

    while (!terminated && b != ParserInput.EndOfInput) {
      val segment = b & varintSegmentMask
      if (segment != 0) {
        if (shift >= 64 || (shift > 64 - VarintSegmentLength && (segment >>> (64 - shift)) != 0))
          fitsInLong = false
        else
          value |= segment.toLong << shift
      }
      terminated = (b & varintContinuationBit) == 0
      shift += VarintSegmentLength
      if (!terminated) b = input.nextByte()
    }

    Either.cond(terminated, RawVarint(value, fitsInLong, start), Cause.VarintMissingTerminalByte)
  }

  private def toBinaryString(input: ParserInput, raw: RawVarint): BinaryString =
    if (raw.fitsInLong)
      BinaryString(raw.value)
    else
      BinaryString.unsafe(
        input.bytesSince(raw.start).map { b =>
          val binaryString = BinaryString(b & varintSegmentMask)
          s"${"0".repeat(VarintSegmentLength - binaryString.length)}$binaryString"
        }.reduce((acc, s) => s"$s$acc")
      )

  private val varintContinuationBit: Int = 0x80
  private val varintSegmentMask: Int = 0x7f

  private def parseI64(input: ParserInput): Either[ParsingFailure, Encoding.I64] =
    input
      .scoped(takeOrFail(input, 8, Discriminant.I64))
      .map(bytes => Encoding.I64(
        ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN).getDouble
      ))

  private def parseI32(input: ParserInput): Either[ParsingFailure, Encoding.I32] =
    input
      .scoped(takeOrFail(input, 4, Discriminant.I32))
      .map(bytes => Encoding.I32(
        ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN).getFloat
      ))

  private def parseMessageHelper(input: ParserInput): Either[ParsingFailure, Encoding.Message] =
    parseFields(OpenMessage(input, parent = None))

  /** A message with fields still to parse.
    *
    * @param parent the message that this one is nested in, and the number of the field it's a value of
    */
  private final class OpenMessage(val input: ParserInput, val parent: Option[(OpenMessage, FieldNumber)]) {
    // Prepending and reversing at the end avoids the quadratic cost of appending
    // to lists when a message has many values for a single field
    private var reversedFields: Map[FieldNumber, List[Encoding]] = Map.empty

    def add(fieldNumber: FieldNumber, value: Encoding): Unit =
      reversedFields += fieldNumber -> (value +: reversedFields.getOrElse(fieldNumber, List.empty))

    def close(): Encoding.Message =
      // Most messages only have one value for each field, which leaves nothing to reverse
      if (reversedFields.forall((_, values) => values.tail.isEmpty)) Encoding.Message(reversedFields)
      else Encoding.Message(reversedFields.view.mapValues(_.reverse).toMap)
  }

  /** Parses the rest of a message, and of those it's nested in. A nested message is opened and carried on
    * with, rather than parsed by a call of its own, so that deep nesting can't overflow the stack. */
  @tailrec
  private def parseFields(message: OpenMessage): Either[ParsingFailure, Encoding.Message] =
    if (message.input.fullyParsed)
      message.parent match {
        case None =>
          Right(message.close())
        case Some((parent, fieldNumber)) =>
          parent.add(fieldNumber, message.close())
          parseFields(parent)
      }
    else
      parseTag(message.input) match {
        case Left(failure) =>
          Left(failure)
        case Right((fieldNumber, Discriminant.Message)) =>
          takeMessage(message.input) match {
            case Left(failure) => Left(failure)
            case Right(nested) => parseFields(OpenMessage(nested, Some((message, fieldNumber))))
          }
        case Right((fieldNumber, discriminant)) =>
          parseValue(message.input, discriminant) match {
            case Left(failure) =>
              Left(failure)
            case Right(value) =>
              message.add(fieldNumber, value)
              parseFields(message)
          }
      }

  private def parseValue(input: ParserInput, discriminant: Discriminant): Either[ParsingFailure, Encoding] =
    discriminant match {
      case Discriminant.Varint => parseVarint(input)
      case Discriminant.I64 => parseI64(input)
      case Discriminant.I32 => parseI32(input)
      case Discriminant.Len => parseLenField(input)
      case Discriminant.Message => takeMessage(input).flatMap(parseMessageHelper)
    }

  @tailrec
  private def parseFieldReversed(
    input: ParserInput,
    fieldNumber: FieldNumber,
    acc: List[Encoding]
  ): Either[ParsingFailure, List[Encoding]] =
    if (input.fullyParsed)
      Right(acc)
    else
      parseTag(input).flatMap {
        case (`fieldNumber`, discriminant) => parseValue(input, discriminant).map(_ +: acc)
        case (_, discriminant) => skipValue(input, discriminant).map(_ => acc)
      } match {
        case Left(failure) => Left(failure)
        case Right(updated) => parseFieldReversed(input, fieldNumber, updated)
      }

  /** Moves past a value. What's in a nested message isn't checked. */
  private def skipValue(input: ParserInput, discriminant: Discriminant): Either[ParsingFailure, Unit] =
    discriminant match {
      case Discriminant.Varint => input.scoped(readVarint(input)).map(_ => ())
      case Discriminant.I64 => input.scoped(takeInputOrFail(input, 8, discriminant)).map(_ => ())
      case Discriminant.I32 => input.scoped(takeInputOrFail(input, 4, discriminant)).map(_ => ())
      case Discriminant.Len =>
        parseLength(input, discriminant).flatMap(length =>
          input.scoped(takeInputOrFail(input, length, discriminant)).map(_ => ())
        )
      case Discriminant.Message => takeMessage(input).map(_ => ())
    }

  private def parseTag(input: ParserInput): Either[ParsingFailure, (FieldNumber, Discriminant)] =
    input.scoped(
      readVarint(input).flatMap(raw =>
        for {
          fieldNumber <- parseFieldNumber(input, raw)
          discriminant <- parseDiscriminant(raw)
        } yield (fieldNumber, discriminant)
      )
    )

  private def parseFieldNumber(input: ParserInput, raw: RawVarint): Either[Cause, FieldNumber] = {
    val encoded = raw.value >>> Discriminant.maxBitLength
    if (raw.fitsInLong && fitsInUnsignedInt(encoded))
      Either.cond(encoded.toInt >= 0, FieldNumber(encoded.toInt), Cause.NegativeFieldNumber(encoded.toInt))
    else {
      val binary = toBinaryString(input, raw)
      Left(Cause.FailedToParseFieldNumber(binary.dropRight(Discriminant.maxBitLength)))
    }
  }

  private def parseDiscriminant(raw: RawVarint): Either[Cause, Discriminant] = {
    val ordinal = (raw.value & ((1 << Discriminant.maxBitLength) - 1)).toInt
    Discriminant.from(ordinal).toRight(
      Cause.UnrecognisedDiscriminant(ordinal)
    )
  }

  private def parseLenField(input: ParserInput): Either[ParsingFailure, Encoding.Len] =
    parseLength(input, Discriminant.Len).flatMap(length =>
      input
        .scoped(takeOrFail(input, length, Discriminant.Len))
        .map(Encoding.Len.apply)
    )

  /** Takes the bytes of a nested message, without looking at what's in them */
  private def takeMessage(input: ParserInput): Either[ParsingFailure, ParserInput] =
    parseLength(input, Discriminant.Message).flatMap(length =>
      input.scoped(takeInputOrFail(input, length, Discriminant.Message))
    )

  private def takeInputOrFail(input: ParserInput, n: Int, discriminant: Discriminant)(
    using input.Scope
  ): Either[Cause, ParserInput] = {
    val taken = input.takeInput(n)
    Either.cond(
      taken.length == n,
      taken,
      Cause.NotEnoughBytesRemaining(n, discriminant)
    )
  }

  private def takeOrFail(input: ParserInput, n: Int, discriminant: Discriminant)(
    using input.Scope
  ): Either[Cause, Array[Byte]] = {
    val bytes = input.take(n)
    Either.cond(
      bytes.length == n,
      bytes,
      Cause.NotEnoughBytesRemaining(n, discriminant)
    )
  }

  private def parseLength(
    input: ParserInput,
    discriminant: Discriminant
  ): Either[ParsingFailure, Int] =
    input.scoped(
      readVarint(input).flatMap(raw =>
        if (raw.fitsInLong && fitsInUnsignedInt(raw.value))
          Either.cond(raw.value.toInt >= 0, raw.value.toInt, Cause.NegativeLength(raw.value.toInt, discriminant))
        else
          Left(Cause.FailedToParseLength(toBinaryString(input, raw), discriminant))
      )
    )

  private def fitsInUnsignedInt(l: Long): Boolean =
    (l >>> 32) == 0
}
