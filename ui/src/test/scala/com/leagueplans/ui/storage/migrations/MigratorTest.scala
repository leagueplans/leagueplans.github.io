package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.SchemaVersion
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.storage.ExportedPlanDecoder
import com.leagueplans.ui.storage.model.{PlanExport, StepMappings}
import com.leagueplans.ui.testutils.readFile
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{EitherValues, TryValues}

import scala.concurrent.{ExecutionContext, Future, Promise}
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

  private def readSample(version: SchemaVersion): PlanExport = {
    val path = s"ui/src/test/resources/migration-samples/$version/${samples(version)}/before.plan"
    Decoder.decodeMessage[PlanExport](readFile(path).success.value).value
  }

  /** The version of the plan once it's been brought up to date and decoded, or why it's refused */
  private def decode(plan: PlanExport): Future[Either[Any, SchemaVersion]] = {
    val owner = new ManualOwner
    val result = Promise[Either[Any, SchemaVersion]]()
    ExportedPlanDecoder
      .decode(plan)
      .foreach(decoded => result.trySuccess(decoded.map((metadata, _) => metadata.schemaVersion)): Unit)(using owner)

    result.future.map { migrated =>
      owner.killSubscriptions()
      migrated
    }
  }

  "Migrator" - {
    "brings a plan from each older version up to date, so that it can be opened" - {
      SchemaVersion.values.toList.tail.foreach(version =>
        s"from before $version" in {
          decode(readSample(version)).map(_ shouldEqual Right(SchemaVersion.values.last))
        }
      )
    }

    "for an older plan with a root that has lost its list of substeps" - {
      val lost = Step.ID.fromString("lost")
      val plan = {
        val sample = readSample(SchemaVersion.V11)
        val mappings = Decoder.decode[StepMappings](sample.mappings).value
        sample.copy(mappings = Encoder.encode(mappings.copy(roots = lost +: mappings.roots)))
      }

      "leaves the root out if its file was lost too" in {
        decode(plan).map(_ shouldEqual Right(SchemaVersion.values.last))
      }

      "refuses the plan if the root's file is there, but damaged" in {
        val damaged = Encoding.Len(Array[Byte](3, 5, 1))
        decode(plan.copy(steps = plan.steps + (lost -> damaged))).map(_ shouldBe a[Left[?, ?]])
      }
    }

    "tells a plan from a newer version apart from a damaged one" in {
      def run(version: Encoding): Future[Any] = {
        val metadata = Encoder.encode((Encoder.encode("Plan"), Encoder.encode(0.0), version))
        val owner = new ManualOwner
        val result = Promise[Any]()
        Migrator.run(PlanExport(metadata, metadata, metadata, Map.empty)).foreach(r => result.trySuccess(r): Unit)(using owner)
        result.future.map { result => owner.killSubscriptions(); result }
      }
      // One past the last version, with the same empty contents
      val number = Encoder.encode(SchemaVersion.values.length)(using Encoder.unsignedIntEncoder)
      val (_, contents) = Encoder.encode(SchemaVersion.values.last).as[(Encoding, Encoding)].value
      val next = Encoder.encode((number, contents))
      for {
        newer <- run(next)
        damaged <- run(Encoder.encode("not a version"))
      } yield {
        newer shouldEqual Left(MigrationError.FromNewerVersion)
        damaged should not equal newer
        damaged shouldBe a[Left[?, ?]]
      }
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
