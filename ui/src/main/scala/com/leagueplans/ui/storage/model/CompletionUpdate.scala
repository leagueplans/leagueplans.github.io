package com.leagueplans.ui.storage.model

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.plan.{Completion, Step}

object CompletionUpdate {
  given Encoder[CompletionUpdate] = Encoder.derived
  given Decoder[CompletionUpdate] = Decoder.derived
}

/** A change to which of the plan's steps are ticked. It isn't an edit to the plan itself, so it doesn't
  * change when the plan was last edited. */
final case class CompletionUpdate(ticked: Set[Step.ID], unticked: Set[Step.ID]) {
  def applyTo(completion: Completion): Completion =
    Completion(completion.ticked -- unticked ++ ticked)
}
