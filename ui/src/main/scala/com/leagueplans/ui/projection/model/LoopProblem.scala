package com.leagueplans.ui.projection.model

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.plan.StopCondition

object LoopProblem {
  given Encoder[LoopProblem] = Encoder.derived
  given Decoder[LoopProblem] = Decoder.derived
}

/** Something that went wrong with a step that repeats until a condition is met
  *
  * @param where for a step inside others that repeat, the first few places where the problem
  *              happened, such as "Fishing trip (2nd time) › Fly fish (13th time)"
  * @param places how many places there were, or 0 for a step that isn't inside others that repeat
  * @param conditions the conditions at fault, or none for a problem with the loop as a whole,
  *                   such as reaching the limit
  */
final case class LoopProblem(message: String, where: List[String], places: Int, conditions: List[StopCondition])
