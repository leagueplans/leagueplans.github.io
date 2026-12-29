package com.leagueplans.uicommon.utils.scala

object StringOps {
  extension (self: String) {
    /** The start of the text, no longer than the given length. An emoji counts as two characters, so
      * one that would be cut in half is left out. */
    def takeWhole(length: Int): String = {
      val start = self.take(length)
      if (start.length < self.length && start.lastOption.exists(_.isHighSurrogate)) start.init
      else start
    }
  }
}
