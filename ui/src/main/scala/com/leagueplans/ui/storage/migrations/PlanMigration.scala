package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.encoding.Encoder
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

  /** Migrates each step's details, and moves the plan on to the new version. For a change to
    * what's in a step, which leaves the plan's settings and structure alone. */
  final protected def migrateSteps(plan: PlanExport)(
    migrateDetails: Encoding => MigrationResult[Encoding]
  ): MigrationResult[PlanExport] =
    for {
      (name, timestamp, schemaVersion) <- plan.metadata.as[(Encoding, Encoding, SchemaVersion)]
      _ <- validateInputVersion(schemaVersion)
      updatedSteps <- migrateList(plan.steps.toList)((id, details) => migrateDetails(details).map((id, _)))
    } yield plan.copy(
      metadata = Encoder.encode((name, timestamp, toVersion)),
      steps = updatedSteps.toMap
    )
}
