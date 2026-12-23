package com.leagueplans.ui.model.player.skill

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas

object Exp {
  def apply(i: Int): Exp =
    new Exp(i * 10) {}

  def apply(d: Double): Exp =
    new Exp((d * 10).toInt) {}

  /** The most exp a skill can have, past which the game gives no more */
  val max: Exp = Exp(200000000)

  /** Exp is stored in tenths, so this is exact where apply(Double) can be off by a tenth */
  def tenths(n: Int): Exp =
    new Exp(n) {}

  given Ordering[Exp] = Ordering.by(_.raw)

  given Encoder[Exp] = Encoder.intEncoder.contramap(_.raw)
  given Decoder[Exp] = Decoder.intDecoder.map(new Exp(_) {})
}

sealed abstract case class Exp(raw: Int) {
  def +(other: Exp): Exp =
    new Exp(raw + other.raw) {}

  def -(other: Exp): Exp =
    new Exp(raw - other.raw) {}

  def *(multiplier: Int): Exp =
    new Exp(raw * multiplier) {}

  def *(multiplier: Double): Exp =
    new Exp((raw * multiplier).toInt) {}

  /** Such as "1,250", or "37.5" when it isn't a whole number */
  override def toString: String = {
    val whole = (raw / 10).withCommas
    val tenth = raw % 10
    if (tenth == 0) whole else s"$whole.$tenth"
  }
}
