package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.encoding.Encoder

import scala.annotation.tailrec

private type MigrationResult[T] = Either[DecodingFailure | MigrationError, T]
private type Migration = Encoding => MigrationResult[Encoding]

private def encodeCoproduct[T : Encoder](ordinal: Int, value: T): Encoding =
  Encoder.encode((
    Encoder.encode(ordinal)(using Encoder.unsignedIntEncoder),
    Encoder.encode(value)
  ))

private def decodeOrdinal(coproduct: Encoding): MigrationResult[(Int, Encoding)] = {
  given Decoder[Int] = Decoder.unsignedIntDecoder
  coproduct.as[(Int, Encoding)]
}

@tailrec
private def migrateList[In, Out](
  list: List[In],
  acc: List[Out] = List.empty
)(migration: In => MigrationResult[Out]): MigrationResult[List[Out]] =
  list match {
    case Nil => Right(acc.reverse)
    case h :: t =>
      migration(h) match {
        case Left(error) => Left(error)
        case Right(updatedEffect) => migrateList(t, updatedEffect :: acc)(migration)
      }
  }
