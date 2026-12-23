package com.leagueplans.codec

private[codec] enum Discriminant {
  case Varint, I64, I32, Len, Message
}

private[codec] object Discriminant {
  // `values` copies its array each time, and there's a discriminant to read for every field
  private val byOrdinal = values.toVector

  def from(i: Int): Option[Discriminant] =
    byOrdinal.lift(i)

  val maxBitLength = 3
}
