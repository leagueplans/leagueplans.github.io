package com.leagueplans.codec.writing

import com.leagueplans.codec.VarintSegmentLength

import java.util

/** A growing array of bytes, which a length can be put in front of what's already been written to.
  * Scala's own builders can only add to the end. */
private[writing] final class ByteBuilder {
  private var bytes = new Array[Byte](64)
  private var size = 0

  def length: Int = size

  def addOne(byte: Byte): Unit = {
    ensureRoomFor(1)
    bytes(size) = byte
    size += 1
  }

  def addAll(added: Array[Byte]): Unit = {
    ensureRoomFor(added.length)
    System.arraycopy(added, 0, bytes, size, added.length)
    size += added.length
  }

  def addVarint(value: Long): Unit =
    insertVarint(size, value)

  /** Moves everything from `position` on along to make room */
  def insertVarint(position: Int, value: Long): Unit = {
    val added = varintLength(value)
    ensureRoomFor(added)
    if (position < size) System.arraycopy(bytes, position, bytes, position + added, size - position)
    var remaining = value
    var i = position
    while ((remaining & ~0x7fL) != 0) {
      bytes(i) = ((remaining & 0x7f) | 0x80).toByte
      remaining = remaining >>> VarintSegmentLength
      i += 1
    }
    bytes(i) = remaining.toByte
    size += added
  }

  def result(): Array[Byte] =
    util.Arrays.copyOf(bytes, size)

  private def varintLength(value: Long): Int = {
    var remaining = value >>> VarintSegmentLength
    var length = 1
    while (remaining != 0) {
      remaining = remaining >>> VarintSegmentLength
      length += 1
    }
    length
  }

  private def ensureRoomFor(added: Int): Unit =
    if (size + added > bytes.length)
      bytes = util.Arrays.copyOf(bytes, math.max(bytes.length * 2, size + added))
}
