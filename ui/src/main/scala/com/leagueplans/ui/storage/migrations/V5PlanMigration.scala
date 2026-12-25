package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.SchemaVersion
import com.leagueplans.ui.storage.model.PlanExport

object V5PlanMigration extends PlanMigration {
  val fromVersion: SchemaVersion = SchemaVersion.V4
  val toVersion: SchemaVersion = SchemaVersion.V5

  def apply(plan: PlanExport): MigrationResult[PlanExport] =
    migrateSteps(plan)(migrateDetails)

  private def migrateDetails(details: Encoding): MigrationResult[Encoding] =
    details
      .as[(Encoding, List[Encoding], List[Encoding])]
      .map((description, effects, requirements) =>
        Encoder.encode(
          (description, effects, requirements, defaultRepetitions, defaultDuration)
        )
      )

  private val defaultRepetitions: Encoding =
    Encoder.encode(0)

  private val defaultDuration: Encoding =
    Encoder.encode((
      0, // Length
      encodeCoproduct(ordinal = /* Ticks */ 0, value = EmptyTuple) // Unit
    ))
}
