package com.leagueplans.codec.parsing

import com.leagueplans.codec.Discriminant

import java.util.Arrays

private[codec] object WellFormedCheck {
  /** Whether `bytes` would parse as a message */
  def apply(bytes: Array[Byte]): Boolean =
    new WellFormedCheck(bytes).check()

  private val invalid = -1L
  private val discriminantMask = (1 << Discriminant.maxBitLength) - 1
}

/** Follows the same rules as [[Parser]], but can only say whether a message is well-formed, rather than
  * what's wrong with it. In return it creates no objects for what it reads, which makes it about 20 times
  * faster than parsing.
  */
private final class WellFormedCheck(bytes: Array[Byte]) {
  import WellFormedCheck.*

  private var position = 0

  /** Where the message being read ends */
  private var end = bytes.length

  /** Where each of the messages that it's nested in ends, the innermost last. Kept here, rather than by
    * calling a method for each message, so that deep nesting can't overflow the stack. */
  private var outerEnds = new Array[Int](16)
  private var depth = 0

  def check(): Boolean = {
    var wellFormed = true
    while (wellFormed && (position < end || depth > 0))
      if (position < end) wellFormed = skipField() else leaveMessage()
    wellFormed
  }

  private def enterMessage(length: Int): Unit = {
    if (depth == outerEnds.length) outerEnds = Arrays.copyOf(outerEnds, depth * 2)
    outerEnds(depth) = end
    depth += 1
    end = position + length
  }

  private def leaveMessage(): Unit = {
    depth -= 1
    end = outerEnds(depth)
  }

  // Each of these returns whether what it moved past was well-formed

  /** Moves past a field, or into it if it's a message */
  private def skipField(): Boolean = {
    val tag = readVarint()
    if (tag == invalid || (tag >>> Discriminant.maxBitLength) > Int.MaxValue)
      false
    else
      // The ordinals of Discriminant's cases, as looking up the case itself would create an object
      (tag.toInt & discriminantMask) match {
        case 0 /* Varint */ => skipVarint()
        case 1 /* I64 */ => skipBytes(8)
        case 2 /* I32 */ => skipBytes(4)
        case 3 /* Len */ =>
          val length = readVarint()
          length != invalid && skipBytes(length)
        case 4 /* Message */ =>
          val length = readVarint()
          val fits = length != invalid && length <= end - position
          if (fits) enterMessage(length.toInt)
          fits
        case _ => false
      }
  }

  private def skipBytes(n: Long): Boolean = {
    val enough = n <= end - position
    if (enough) position += n.toInt
    enough
  }

  private def skipVarint(): Boolean = {
    var terminated = false
    while (!terminated && position < end) {
      terminated = bytes(position) >= 0
      position += 1
    }
    terminated
  }

  /** The value of the next varint, or `invalid` if it doesn't terminate, or is far too large to be a tag
    * or a length. It can be longer than its value needs, as its last segments can be zeros. */
  private def readVarint(): Long = {
    val start = position
    if (!skipVarint())
      invalid
    else {
      var value = 0L
      var shift = 0
      var i = start
      while (i < position) {
        val segment = bytes(i) & 0x7f
        if (segment != 0) {
          if (shift > 49) return invalid
          value |= segment.toLong << shift
        }
        shift += 7
        i += 1
      }
      value
    }
  }
}
