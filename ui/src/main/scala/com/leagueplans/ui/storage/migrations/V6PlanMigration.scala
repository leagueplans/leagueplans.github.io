package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.SchemaVersion
import com.leagueplans.ui.storage.model.PlanExport

object V6PlanMigration extends PlanMigration {
  val fromVersion: SchemaVersion = SchemaVersion.V5
  val toVersion: SchemaVersion = SchemaVersion.V6

  def apply(plan: PlanExport): MigrationResult[PlanExport] =
    migrateSteps(plan)(migrateDetails)

  private def migrateDetails(details: Encoding): MigrationResult[Encoding] =
    details
      .as[(Encoding, List[Encoding], List[Encoding], Int, Encoding)]
      .map((description, effects, requirements, repetitions, duration) =>
        Encoder.encode(
          (description, effects, requirements, if repetitions == 0 then 1 else repetitions, duration)
        )
      )
}
