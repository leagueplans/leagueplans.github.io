package com.leagueplans.ui.storage

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Plan, Step, StepDetails}
import com.leagueplans.ui.storage.migrations.{MigrationError, Migrator}
import com.leagueplans.ui.storage.model.{PlanExport, PlanMetadata, StepMappings}
import com.raquo.airstream.core.EventStream

object ExportedPlanDecoder {
  private type ForestBuilder =
    (Map[Step.ID, Step], Map[Step.ID, List[Step.ID]], List[Step.ID]) => Either[String, Forest[Step.ID, Step]]

  /** For plans we've stored ourselves. The only faults rejected are those that would hang the app,
    * and missing steps, so that users aren't locked out of plans that open today. A plan with a step
    * missing couldn't be opened once it had been saved again. */
  def decode(input: PlanExport): EventStream[Either[DecodingFailure | MigrationError, (PlanMetadata, Plan)]] =
    decode(input, (steps, parentsToChildren, roots) =>
      (roots.iterator ++ parentsToChildren.valuesIterator.flatten).find(!steps.contains(_))
        .toLeft(()).left.map(id => s"Step $id is missing")
        .flatMap(_ => Forest.acyclic(steps, parentsToChildren, roots))
    )

  /** For plan files provided by users, which must describe a well-formed forest */
  def decodeImport(input: PlanExport): EventStream[Either[DecodingFailure | MigrationError, (PlanMetadata, Plan)]] =
    decode(input, Forest.validated)

  private def decode(
    input: PlanExport,
    toForest: ForestBuilder
  ): EventStream[Either[DecodingFailure | MigrationError, (PlanMetadata, Plan)]] =
    Migrator.run(input).map(maybeData =>
      for {
        data <- maybeData
        metadata <- Decoder.decode[PlanMetadata](data.metadata)
        mappings <- Decoder.decode[StepMappings](data.mappings)
        strays = findStrays(data.steps.keySet, mappings)
        steps <- decodeSteps(data.steps -- strays)
        settings <- Decoder.decode[Plan.Settings](data.settings)
        forest <- toForest(steps, mappings.toChildren -- strays, mappings.roots).left.map(reason =>
          DecodingFailure(s"Invalid plan structure: $reason")
        )
      } yield (metadata, Plan(metadata.name, forest, settings))
    )

  /** Steps that aren't in the plan. Each step is saved apart from the plan's structure, so closing the
    * app while one is being added or deleted can leave it behind. */
  private def findStrays(steps: Set[Step.ID], mappings: StepMappings): Set[Step.ID] = {
    val placed = mappings.roots.toSet ++ mappings.toChildren.valuesIterator.flatten
    (steps ++ mappings.toChildren.keySet).filter(id =>
      !placed.contains(id) && mappings.toChildren.get(id).forall(_.isEmpty)
    )
  }

  private def decodeSteps(
    encodedSteps: Map[Step.ID, Encoding]
  ): Either[DecodingFailure, Map[Step.ID, Step]] = {
    var decodingFailures = 0

    val steps = 
      encodedSteps.foldLeft(Map.empty[Step.ID, StepDetails]) { case (acc, (id, encoding)) =>
        Decoder.decode[StepDetails](encoding) match {
          case Left(_) => 
            decodingFailures += 1
            acc
            
          case Right(step) => 
            acc + (id -> step)
        }
      }
      
    Either.cond(
      decodingFailures == 0,
      steps.map((id, details) => (id, Step(id, details))),
      DecodingFailure(s"Failed to decode $decodingFailures steps")
    )
  }
}
