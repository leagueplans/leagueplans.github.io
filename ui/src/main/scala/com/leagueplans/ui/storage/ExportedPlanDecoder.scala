package com.leagueplans.ui.storage

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Completion, Plan, Step, StepDetails}
import com.leagueplans.ui.storage.migrations.{MigrationError, Migrator}
import com.leagueplans.ui.storage.model.{PlanExport, StepMappings}
import com.raquo.airstream.core.EventStream
import org.scalajs.dom.console

object ExportedPlanDecoder {
  /** Faults in the plan's structure are reconciled, so that users aren't locked out of their plans.
    * Missing steps are rejected, as a plan with a step missing couldn't be opened once it had been
    * saved again. */
  def decode(input: PlanExport): EventStream[Either[DecodingFailure | MigrationError, (PlanMetadata, Plan)]] =
    Migrator.run(input).map(maybeData =>
      for {
        data <- maybeData
        metadata <- Decoder.decode[PlanMetadata](data.metadata)
        // The steps from before migrating, as migrating leaves out any that are damaged. A damaged root
        // isn't a lost one, so the plan is refused rather than opened without it.
        mappings <- Decoder.decode[StepMappings](data.mappings).map(_.withoutLostRoots(input.steps.keySet).reconciled)
        // Each step is saved apart from the plan's structure, so closing the app while one is being
        // added or deleted can leave behind a step that isn't in the plan
        steps <- decodeSteps(data.steps.filter((id, _) => mappings.toChildren.contains(id)))
        _ <- mappings.toChildren.keysIterator.find(!steps.contains(_))
          .toLeft(()).left.map(id => DecodingFailure(s"Invalid plan structure: Step $id is missing"))
        settings <- Decoder.decode[Plan.Settings](data.settings)
      } yield {
        val completion = decodeCompletion(data.completion, steps.keySet)
        (metadata, Plan(metadata.name, Forest.from(steps, mappings.toChildren, mappings.roots), settings, completion))
      }
    )

  /** Which steps are done is never worth refusing a plan for. A new plan has nothing to undo, so ticks for
    * steps that aren't in it are left behind. */
  private def decodeCompletion(encoding: Option[Encoding], steps: Set[Step.ID]): Completion =
    encoding.map(Decoder.decode[Completion](_)) match {
      case Some(Right(completion)) => Completion(completion.ticked.intersect(steps))
      case Some(Left(failure)) =>
        console.warn(s"Couldn't decode which steps are done, so none are: ${failure.getMessage}")
        Completion.none
      case None => Completion.none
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
