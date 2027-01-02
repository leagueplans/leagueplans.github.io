package com.leagueplans.ui.dom.plans

import com.leagueplans.planformat.{PlanMetadata, SchemaVersion}
import com.leagueplans.ui.storage.model.PlanID
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js.Date

final class PlanRowTest extends AnyFreeSpec with Matchers {
  "PlanRow" - {
    "listing plans newest first" - {
      "puts the most recently edited first, whatever the order they were given in" in {
        val old = PlanID.fromString("old")
        val recent = PlanID.fromString("recent")
        val plans = Map(
          old -> PlanMetadata("Old", new Date(1000), SchemaVersion.values.last),
          recent -> PlanMetadata("Recent", new Date(2000), SchemaVersion.values.last)
        )
        PlanRow.newestFirst(plans).map(_._1) shouldEqual List(recent, old)
      }
    }
  }
}
