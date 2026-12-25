package com.leagueplans.ui.storage.migrations

import com.leagueplans.planformat.SchemaVersion
import com.leagueplans.ui.storage.model.PlanExport

trait PlanMigration {
  def fromVersion: SchemaVersion
  def toVersion: SchemaVersion

  def apply(plan: PlanExport): MigrationResult[PlanExport]

  final protected def validateInputVersion(input: SchemaVersion): Either[MigrationError, Unit] =
    Either.cond(
      input == fromVersion,
      right = (),
      left = MigrationError.UnsupportedInputSchema(input = input, supported = fromVersion)
    )
}
