package com.leagueplans.shareworker

import org.scalajs.dom.crypto

import scala.scalajs.js.typedarray.{Int32Array, Int8Array, TA2AB}

/** Random values that can't be predicted */
private[shareworker] object Randomness {
  def ints(n: Int): List[Int] = {
    val values = new Int32Array(n)
    crypto.getRandomValues(values)
    values.toList
  }

  def bytes(n: Int): Array[Byte] = {
    val values = new Int8Array(n)
    crypto.getRandomValues(values)
    values.toArray
  }
}
