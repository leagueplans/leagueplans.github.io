package com.leagueplans.codec

import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.writing.Writer

import scala.annotation.tailrec

sealed trait Encoding {
  def as[T : Decoder]: Either[DecodingFailure, T] = Decoder.decode(this)
  def getBytes: Array[Byte] = Writer.write(this)
}

object Encoding {
  /** Whether there are more than `depth` messages nested inside one another in the encoding */
  def isNestedDeeperThan(encoding: Encoding, depth: Int): Boolean =
    isNestedDeeperThan(nestedMessages(encoding), depth)

  // Goes a level at a time, rather than calling itself for each message, as that could overflow the stack
  @tailrec
  private def isNestedDeeperThan(level: List[Message], depth: Int): Boolean =
    if (level.isEmpty) false
    else if (depth <= 0) true
    else isNestedDeeperThan(level.flatMap(nestedMessages), depth - 1)

  private def nestedMessages(encoding: Encoding): List[Message] =
    encoding match {
      case Message(fields) => fields.valuesIterator.flatten.collect { case message: Message => message }.toList
      case _ => List.empty
    }

  final case class Varint(value: BinaryString) extends Encoding
  final case class I64(value: Double) extends Encoding
  final case class I32(value: Float) extends Encoding
  final case class Len(value: Array[Byte]) extends Encoding {
    override def toString: String =
      s"Len(<${value.length} bytes>)"
  }

  final case class Message(value: Map[FieldNumber, List[Encoding]]) extends Encoding {
    def get(fieldNumber: FieldNumber): List[Encoding] =
      value.getOrElse(fieldNumber, List.empty)

    override def toString: String =
      s"Message(${value.mkString(", ")})"
  }
}
