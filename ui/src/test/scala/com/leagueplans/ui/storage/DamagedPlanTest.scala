package com.leagueplans.ui.storage

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.storage.migrations.*
import com.leagueplans.ui.storage.model.{PlanExport, SchemaVersion}
import com.leagueplans.ui.testutils.readFile
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{OptionValues, TryValues}

import scala.util.{Random, Try, Using}

/** Plan files come from other people, and can be cut short or altered on the way. Whatever is in one,
  * importing it should give a plan or say why not. Anything thrown would leave the import waiting. */
final class DamagedPlanTest extends AnyFreeSpec with Matchers with OptionValues with TryValues {
  private val migrations: List[PlanMigration] =
    List(
      V2PlanMigration, V3PlanMigration, V4PlanMigration, V5PlanMigration, V6PlanMigration,
      V7PlanMigration, V8PlanMigration, V9PlanMigration, V10PlanMigration, V11PlanMigration
    )

  // Small ones, saved by different versions, so that many can be damaged quickly
  private val samples: List[(name: String, bytes: Array[Byte])] =
    List(
      "V2/empty/before", "V3/leagues-2/before", "V4/crystal-of-memories/before", "V5/single-step/before",
      "V7/removed-items/before", "V8/removed-quest/before", "V9/item-quantities/before",
      "V9/item-requirements/before", "V10/gain-exp/before", "V10/gain-exp/after"
    ).map(name => (name, readFile(s"ui/src/test/resources/migration-samples/$name.plan").success.value))

  /** What importing a file does, or None if it gives no answer. The migrations are applied here
    * rather than by the `Migrator`, which loads each one separately, and so can't answer at once. */
  private def importPlan(bytes: Array[Byte]): Option[Either[Any, Any]] =
    Decoder.decodeMessage[PlanExport](bytes).flatMap(migrate) match {
      case Left(error) => Some(Left(error))
      case Right(plan) =>
        Using(new ManualOwner) { owner =>
          var result = Option.empty[Either[Any, Any]]
          ExportedPlanDecoder.decode(plan).recoverToTry.foreach(answer => result = Some(answer.get))(using owner)
          result
        }(using _.killSubscriptions()).get
    }

  private def migrate(plan: PlanExport): Either[Any, PlanExport] =
    migrations.foldLeft[Either[Any, PlanExport]](Right(plan))((plan, migration) =>
      plan.flatMap(plan =>
        plan.metadata.as[(Encoding, Encoding, SchemaVersion)].flatMap((_, _, version) =>
          if (version == migration.fromVersion) migration(plan) else Right(plan)
        )
      )
    )

  private def damage(random: Random, bytes: Array[Byte]): Array[Byte] = {
    val i = random.nextInt(bytes.length)
    random.nextInt(5) match {
      case 0 => bytes.take(i)
      case 1 => bytes.updated(i, random.nextInt(256).toByte)
      case 2 => bytes.updated(i, (bytes(i) ^ (1 << random.nextInt(8))).toByte)
      case 3 => bytes.patch(i, Nil, 1 + random.nextInt(8))
      case _ => bytes.patch(i, bytes.slice(i, i + 1 + random.nextInt(16)), 0)
    }
  }

  "Importing a plan" - {
    samples.foreach((name, bytes) =>
      s"works for an undamaged file: $name" in {
        importPlan(bytes).value shouldBe a[Right[?, ?]]
      }
    )

    // As in a download of a plan with damaged files
    "is refused if part of the plan is only a damaged file's bytes" in {
      val damaged = Encoding.Len(Array[Byte](3, 5, 1))
      samples.foreach { (name, bytes) =>
        val plan = Decoder.decodeMessage[PlanExport](bytes).fold(throw _, identity)
        val withDamage =
          List(plan.copy(metadata = damaged), plan.copy(settings = damaged), plan.copy(mappings = damaged)) ++
            plan.steps.keys.map(id => plan.copy(steps = plan.steps + (id -> damaged)))
        withDamage.foreach(plan =>
          withClue(s"$name: ")(importPlan(Encoder.encode(plan).getBytes).value should matchPattern {
            case Left(_: DecodingFailure) =>
          })
        )
      }
    }

    "always gives an answer for a damaged file" in {
      val random = Random(1)
      (1 to 2000).foreach { i =>
        val (name, bytes) = samples(i % samples.size)
        val damaged = damage(random, bytes)
        withClue(s"$name, damaged to ${damaged.mkString(" ")}:")(Try(importPlan(damaged)).success.value shouldBe defined)
      }
    }
  }
}
