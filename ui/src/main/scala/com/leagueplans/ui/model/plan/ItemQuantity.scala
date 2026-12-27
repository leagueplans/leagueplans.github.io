package com.leagueplans.ui.model.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.uicommon.utils.scala.IntOps.withoutCommas

/** How many of an item a move takes. `Max` is worked out each time the effect applies, so an
  * earlier change to the plan, such as spending less on supplies, carries through to later effects
  * without editing them.
  */
enum ItemQuantity {
  case Exact(count: Int)
  /** As many as can be: all that are held, though a withdrawal stops at what fits in the inventory */
  case Max
}

object ItemQuantity {
  given Encoder[ItemQuantity] = Encoder.derived
  given Decoder[ItemQuantity] = Decoder.derived

  enum Problem {
    case Unreadable, BelowOne, AboveMax
    /** There's a comma that doesn't mark thousands, so it may have been meant as a decimal point */
    case Comma
  }

  /** A typed amount: "max" or "all" for the most, or a count as the bank's amount box takes it */
  def parse(text: String): Either[Problem, ItemQuantity] =
    text.trim match {
      case word if word.equalsIgnoreCase("max") || word.equalsIgnoreCase("all") => Right(Max)
      case other => parseCount(other).map(Exact(_))
    }

  /** A count with the game's bank shortcuts: "k", "m" or "b" after a number for thousands,
    * millions or billions, as in "10k". Unlike in game, the number can have a decimal part, as in
    * "1.5k", and a count that comes out between whole numbers is rounded down. Commas can
    * mark thousands, and the letters don't combine. */
  def parseCount(text: String): Either[Problem, Int] =
    withoutCommas(text.trim).toRight(Problem.Comma).flatMap(_.stripPrefix("+") match {
      case countPattern(number, suffix) =>
        val count = (BigDecimal(number) * multipliers(Option(suffix).fold(' ')(_.head.toLower)))
          .setScale(0, BigDecimal.RoundingMode.FLOOR)
        if (count < 1) Left(Problem.BelowOne)
        else if (count > Int.MaxValue) Left(Problem.AboveMax)
        else Right(count.toInt)
      case other if other.startsWith("-") && countPattern.matches(other.drop(1)) => Left(Problem.BelowOne)
      case _ => Left(Problem.Unreadable)
    })

  /** The text for a count one step up or down from the typed one, as a number box's arrow keys
    * give, going no lower than 1. Nothing for "max", or text that isn't a count. */
  def stepped(text: String, by: Int): Option[String] =
    if (text.trim.isEmpty) Some("1")
    else
      parseCount(text) match {
        case Right(count) => Some((count.toLong + by).max(1).min(Int.MaxValue).toString)
        case Left(Problem.BelowOne) => Some("1")
        case Left(Problem.AboveMax) => Some(Int.MaxValue.toString)
        case Left(Problem.Unreadable | Problem.Comma) => None
      }

  private val countPattern = """(\d+\.?\d*|\.\d+)([kKmMbB])?""".r

  private val multipliers: Map[Char, BigDecimal] =
    Map(' ' -> 1, 'k' -> 1000, 'm' -> 1000000, 'b' -> 1000000000)
}
