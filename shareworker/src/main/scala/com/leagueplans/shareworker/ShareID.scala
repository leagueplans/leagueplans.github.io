package com.leagueplans.shareworker

/** Names a shared plan in its link, such as `curry-leaf.jester-cape.dusty-lamp.toy-ship`. Anyone who knows
  * a plan's ID can read it, so IDs are random, and there are too many (2,050 to the power of 4) to guess.
  */
opaque type ShareID <: String = String

object ShareID {
  private val length = 4
  private val pattern = s"[a-z]+(-[a-z]+)?(\\.[a-z]+(-[a-z]+)?){${length - 1}}".r

  def random(): ShareID =
    Randomness
      .ints(length)
      // Barely favours the first words, as 2^32 isn't a multiple of the number of words
      .map(i => ShareWords.all(java.lang.Integer.remainderUnsigned(i, ShareWords.all.size)))
      .mkString(".")

  /** The ID, if it could be one. Its words needn't be in today's list. */
  def from(raw: String): Option[ShareID] =
    Option.when(pattern.matches(raw))(raw)
}
