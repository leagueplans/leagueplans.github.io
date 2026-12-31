package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.planformat.SchemaVersion
import com.leagueplans.ui.storage.model.PlanExport
import com.leagueplans.uicommon.utils.airstream.EventStreamOps.andThen
import com.leagueplans.uicommon.utils.airstream.JsPromiseOps.asObservable
import com.raquo.airstream.core.EventStream

import scala.scalajs.js.{Promise, dynamicImport}
import scala.util.{Failure, Success}

object Migrator {
  def run(plan: PlanExport): EventStream[MigrationResult[PlanExport]] =
    EventStream
      .fromValue(readVersion(plan))
      .andThen(schemaVersion =>
        toMigration(schemaVersion) match {
          case Some(importedMigration) => run(importedMigration, withoutDamagedSteps(plan)).andThen(run)
          case None => EventStream.fromValue(Right(plan))
        }
      )

  /** The versions are numbered from 0. One that's past the end is for a format that this page doesn't
    * know, rather than damage. */
  private def readVersion(plan: PlanExport): MigrationResult[SchemaVersion] =
    for {
      (_, _, version) <- plan.metadata.as[(Encoding, Encoding, Encoding)]
      (encodedNumber, _) <- version.as[(Encoding, Encoding)]
      number <- Decoder.decode(encodedNumber)(using Decoder.unsignedIntDecoder)
      _ <- Either.cond(number < SchemaVersion.values.length, (), MigrationError.FromNewerVersion)
      known <- version.as[SchemaVersion]
    } yield known

  /** Downloaded plans include the bytes of any files that were damaged. Migrations fail on a step
    * like that, even if it's only one that was left behind and isn't in the plan. If it is in the plan,
    * then the plan is refused later, for missing it. */
  private def withoutDamagedSteps(plan: PlanExport): PlanExport =
    plan.copy(steps = plan.steps.filter {
      case (_, _: Encoding.Len) => false
      case _ => true
    })

  private def toMigration(schemaVersion: SchemaVersion): Option[Promise[PlanMigration]] =
    schemaVersion match {
      case SchemaVersion.V1 => Some(dynamicImport(V2PlanMigration))
      case SchemaVersion.V2 => Some(dynamicImport(V3PlanMigration))
      case SchemaVersion.V3 => Some(dynamicImport(V4PlanMigration))
      case SchemaVersion.V4 => Some(dynamicImport(V5PlanMigration))
      case SchemaVersion.V5 => Some(dynamicImport(V6PlanMigration))
      case SchemaVersion.V6 => Some(dynamicImport(V7PlanMigration))
      case SchemaVersion.V7 => Some(dynamicImport(V8PlanMigration))
      case SchemaVersion.V8 => Some(dynamicImport(V9PlanMigration))
      case SchemaVersion.V9 => Some(dynamicImport(V10PlanMigration))
      case SchemaVersion.V10 => Some(dynamicImport(V11PlanMigration))
      case SchemaVersion.V11 => None
    }

  /** Each migration is downloaded when it's first needed. That can fail, such as in a tab that's been
    * open since before the site was updated, as the update replaces the files that it asks for. */
  private[migrations] def run(
    importedMigration: Promise[PlanMigration],
    plan: PlanExport
  ): EventStream[MigrationResult[PlanExport]] =
    importedMigration.asObservable.recoverToTry.map {
      case Success(migration) => migration(plan)
      case Failure(error) => Left(MigrationError.NotDownloaded(error.getMessage))
    }
}
