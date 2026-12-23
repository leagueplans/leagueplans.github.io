package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.ui.storage.ExportedPlanDecoder
import com.leagueplans.ui.storage.model.{PlanExport, SchemaVersion}
import com.leagueplans.ui.testutils.readFile
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{EitherValues, TryValues}

import scala.concurrent.{ExecutionContext, Promise}
import scala.scalajs.js

final class MigratorTest extends AsyncFreeSpec with Matchers with EitherValues with TryValues {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  /** The migration to each version, with one of its samples */
  private val samples: Map[SchemaVersion, String] = Map(
    SchemaVersion.V2 -> "complex",
    SchemaVersion.V3 -> "armageddon",
    SchemaVersion.V4 -> "arcane-grimoire",
    SchemaVersion.V5 -> "complex",
    SchemaVersion.V6 -> "complex",
    SchemaVersion.V7 -> "merged-items",
    SchemaVersion.V8 -> "removed-quest",
    SchemaVersion.V9 -> "item-quantities",
    SchemaVersion.V10 -> "gain-exp",
    SchemaVersion.V11 -> "real-plan"
  )

  "Migrator" - {
    "brings a plan from each older version up to date, so that it can be opened" - {
      SchemaVersion.values.toList.tail.foreach(version =>
        s"from before $version" in {
          val path = s"ui/src/test/resources/migration-samples/$version/${samples(version)}/before.plan"
          val plan = Decoder.decodeMessage[PlanExport](readFile(path).success.value).value

          val owner = new ManualOwner
          val result = Promise[Either[Any, SchemaVersion]]()
          ExportedPlanDecoder
            .decode(plan)
            .foreach(decoded => result.trySuccess(decoded.map((metadata, _) => metadata.schemaVersion)): Unit)(using owner)

          result.future.map { migrated =>
            owner.killSubscriptions()
            migrated shouldEqual Right(SchemaVersion.values.last)
          }
        }
      )
    }

    "says when a migration can't be downloaded, rather than never finishing" in {
      val plan = PlanExport(Encoding.Len(Array.empty), Encoding.Len(Array.empty), Encoding.Len(Array.empty), Map.empty)
      val missing = js.Promise.reject(js.Error("Failed to fetch")).asInstanceOf[js.Promise[PlanMigration]]
      val owner = new ManualOwner
      val result = Promise[Any]()
      Migrator.run(missing, plan).foreach(migrated => result.trySuccess(migrated): Unit)(using owner)

      result.future.map { migrated =>
        owner.killSubscriptions()
        migrated shouldEqual Left(MigrationError.NotDownloaded("Error: Failed to fetch"))
      }
    }
  }
}
