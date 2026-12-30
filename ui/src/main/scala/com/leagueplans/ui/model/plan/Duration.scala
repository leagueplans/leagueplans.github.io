package com.leagueplans.ui.model.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

import scala.concurrent.duration.{DurationInt, FiniteDuration}

object Duration {
  def ticks(n: Int): Duration =
    Duration(n, Unit.Ticks)

  def seconds(n: Int): Duration =
    Duration(n, Unit.Seconds)

  object Unit {
    given Encoder[Unit] = Encoder.derived
    given Decoder[Unit] = Decoder.derived
  }

  enum Unit {
    case Ticks, Seconds
  }

  given Encoder[Duration] = Encoder.derived
  given Decoder[Duration] = Decoder.derived
}

final case class Duration(length: Int, unit: Duration.Unit) {
  def asScala: FiniteDuration =
    unit match {
      case Duration.Unit.Ticks => 600.milliseconds * length
      case Duration.Unit.Seconds => 1.second * length
    }
    
  def toOption: Option[Duration] =
    Option.when(length != 0)(this)

  /** The unit is ignored when both lengths are zero, so 0 ticks equals 0 seconds. Otherwise the units must match
    * too: 5 ticks and 3 seconds last as long as each other, but aren't equal. */
  override def equals(obj: Any): Boolean =
    obj match {
      case other: Duration => length == other.length && (length == 0 || unit == other.unit)
      case _ => false
    }

  override def hashCode(): Int =
    if (length == 0) 0 else (length, unit).hashCode()
}
