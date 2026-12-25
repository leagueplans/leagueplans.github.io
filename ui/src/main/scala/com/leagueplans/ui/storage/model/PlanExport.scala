package com.leagueplans.ui.storage.model

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.plan.Step

object PlanExport {
  given Encoder[PlanExport] = Encoder.derived
  given Decoder[PlanExport] = Decoder.derived

  /** For plans from outside the app, which could hold anything. Requirements and stop conditions can be
    * nested, and are migrated and decoded recursively, so ones nested thousands deep would overflow the
    * stack. Each condition in a group adds two levels, so this leaves room for a group of over 200. */
  val fileDecoder: Decoder[PlanExport] =
    Decoder[PlanExport].limitedToDepth(500)
}

final case class PlanExport(
  metadata: Encoding,
  settings: Encoding,
  mappings: Encoding,
  steps: Map[Step.ID, Encoding]
) {
  /** Whether any of the plan's files couldn't be parsed, and so is only here as the bytes it holds */
  def isDamaged: Boolean =
    (List(metadata, settings, mappings) ++ steps.values).exists {
      case _: Encoding.Len => true
      case _ => false
    }
}
