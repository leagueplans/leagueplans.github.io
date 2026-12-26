package com.leagueplans.ui.storage.migrations

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.storage.model.{PlanExport, SchemaVersion}

object V4PlanMigration extends PlanMigration {
  val fromVersion: SchemaVersion = SchemaVersion.V3
  val toVersion: SchemaVersion = SchemaVersion.V4

  private val itemIDMigrations: Map[Int, Int] =
    Map(
      13218 -> 11670, // Sage's greaves
        707 -> 11671, // Arcane grimoire
      13200 -> 11671, // Arcane grimoire
      10540 -> 11714, // Trailblazer axe
      10556 -> 11715, // Trailblazer pickaxe
      10550 -> 11716, // Trailblazer harpoon
       4170 -> 13206, // Fairy mushroom
      11678 -> 13206, // Fairy mushroom
       3062 -> 13207, // Crystal of memories/echoes
      11673 -> 13207, // Crystal of memories/echoes
      11672 -> 13207, // Crystal of memories/echoes
      11674 -> 13208, // Banker's note
      11680 -> 13219, // Guardian horn
      14044 -> 14045, // Stone tablet (The Final Dawn)
      // The update that added V4 also gave these IDs to other items. Plans older than V4 can
      // only mean the items that had them first.
      13174 -> 15215, // Clue scroll (master) - 05.35S 26.30E
       9344 -> 15189, // Slice of birthday cake (2014)
       9345 -> 15190, // Slice of birthday cake (2015)
       9346 -> 15191, // Slice of birthday cake (2018)
       9347 -> 15192, // Slice of birthday cake (2020)
      11647 -> 15193, // Slice of birthday cake (2024)
      12477 -> 15806, // Not meat, which has since left the game
    )

  private val migrator = ItemIDMigrator(itemIDMigrations, removedIDs = Set.empty)

  def apply(plan: PlanExport): MigrationResult[PlanExport] =
    for {
      (name, timestamp, schemaVersion) <- plan.metadata.as[(Encoding, Encoding, SchemaVersion)]
      _ <- validateInputVersion(schemaVersion)
      updatedSteps <- migrateList(plan.steps.toList)((id, details) =>
        migrateDetails(details).map((id, _))
      )
    } yield plan.copy(
      metadata = Encoder.encode((name, timestamp, toVersion)),
      steps = updatedSteps.toMap
    )

  private def migrateDetails(details: Encoding): MigrationResult[Encoding] =
    for {
      (description, effects, requirements) <- details.as[(Encoding, List[Encoding], List[Encoding])]
      updatedEffects <- migrator.effects(effects)
      updatedRequirements <- migrator.requirements(requirements)
    } yield Encoder.encode((description, updatedEffects, updatedRequirements))
}
