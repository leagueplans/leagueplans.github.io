package com.leagueplans.ui.projection.model

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

object LoopPasses {
  /** How many passes are kept in full */
  val firstLimit: Int = 4

  given Encoder[LoopPasses] = Encoder.derived
  given Decoder[LoopPasses] = Decoder.derived
}

/** A summary of every pass of a step that repeats until a condition is met.
  *
  * A step can be passed millions of times, by the repetitions of the steps around it. So this never
  * holds more than a few passes, however many there were.
  *
  * @param count how many passes there were
  * @param fewest the fewest repetitions that a pass played
  * @param most the most repetitions that a pass played
  * @param alwaysMet whether the condition was met by the end of every pass
  * @param first the first few passes, up to [[LoopPasses.firstLimit]]. Of the repetitions that went
  *              past a condition, only the first few are kept.
  * @param problems one for each different thing that went wrong, up to a limit
  * @param hasMoreProblems whether that limit left any out
  */
final case class LoopPasses(
  count: Int,
  fewest: Int,
  most: Int,
  alwaysMet: Boolean,
  first: List[LoopRun],
  problems: List[LoopProblem],
  hasMoreProblems: Boolean
)
