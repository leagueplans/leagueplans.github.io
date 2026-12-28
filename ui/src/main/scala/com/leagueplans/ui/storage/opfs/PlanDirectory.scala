package com.leagueplans.ui.storage.opfs

import com.leagueplans.codec.Encoding
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.plan.{Completion, Plan, Step}
import com.leagueplans.ui.storage.model.{CompletionUpdate, PlanExport, Rename, StepMappings, StepUpdates}
import com.leagueplans.ui.storage.opfs.PlanDirectory.*
import com.leagueplans.uicommon.utils.airstream.EventStreamOps.andThen
import com.leagueplans.uicommon.wrappers.opfs.FileSystemError.*
import com.leagueplans.uicommon.wrappers.opfs.{DirectoryHandleLike, FileSystemError}
import com.raquo.airstream.core.EventStream
import org.scalajs.dom.console

object PlanDirectory {
  private val completionFileName = "completed-steps.bin"
  private val metadataFileName = "metadata.bin"
  private val parentChildMappingsFileName = "step-mappings.bin"
  private val settingsFileName = "settings.bin"
  private val stepsDirectoryName = "steps"
}

final class PlanDirectory[T : DirectoryHandleLike](underlying: T) {
  def readMetadata(): EventStream[Either[FileSystemError, PlanMetadata]] =
    underlying.read(metadataFileName)
    
  private def writeMetadata(metadata: PlanMetadata): EventStream[Either[FileSystemError, ?]] =
    underlying.replaceFileContent(metadataFileName, metadata)
    
  private def readSettings(): EventStream[Either[FileSystemError, Plan.Settings]] =
    underlying.read(settingsFileName)
    
  private def writeSettings(settings: Plan.Settings): EventStream[Either[FileSystemError, ?]] =
    underlying.replaceFileContent(settingsFileName, settings)

  /** Reconciles the mappings on every read, rather than saving them when a plan is opened, so that
    * only an edit to the plan's structure overwrites what was there. Both the plan that's opened and
    * the mappings that edits are applied to come from here, so the two always match. */
  private def readMappings(): EventStream[Either[FileSystemError, StepMappings]] =
    underlying
      .read[StepMappings](parentChildMappingsFileName)
      .andThen(withoutLostRoots)
      .map(_.map(_.reconciled))

  /** Finds which steps are saved only if there may be a lost root, as few plans have one */
  private def withoutLostRoots(mappings: StepMappings): EventStream[Either[FileSystemError, StepMappings]] =
    if (mappings.roots.forall(mappings.toChildren.contains))
      EventStream.fromValue(Right(mappings), emitOnce = true)
    else
      acquireStepsDirectory().andThen(_.list()).map(_.map(saved =>
        mappings.withoutLostRoots(saved)
      ))

  private def writeMappings(mappings: StepMappings): EventStream[Either[FileSystemError, ?]] =
    underlying.replaceFileContent(parentChildMappingsFileName, mappings)

  /** Gives nothing if there's no file, as there isn't until a step is done, or if it's damaged */
  private def readCompletion[C : Decoder](): EventStream[Either[FileSystemError, Option[C]]] =
    underlying.read[C](completionFileName).map {
      case Right(completion) => Right(Some(completion))
      case Left(_: FileDoesNotExist) => Right(None)
      case Left(error: (ParsingFailure | DecodingError)) =>
        warnOfLostCompletion(error)
        Right(None)
      case Left(error) => Left(error)
    }

  /** Which steps are done never stops a plan from being opened or copied, whatever's wrong with the file */
  private def readCompletionIfPossible[C : Decoder](): EventStream[Either[FileSystemError, Option[C]]] =
    readCompletion[C]().map {
      case Left(error) =>
        warnOfLostCompletion(error)
        Right(None)
      case result => result
    }

  private def warnOfLostCompletion(error: FileSystemError): Unit =
    console.warn(s"Couldn't read which steps are done, so none are: $error")

  private def writeCompletion(completion: Completion): EventStream[Either[FileSystemError, ?]] =
    underlying.replaceFileContent(completionFileName, completion)

  def create(metadata: PlanMetadata, plan: Plan): EventStream[Either[FileSystemError, ?]] = {
    writeMetadata(metadata)
      .andThen(_ => writeSettings(plan.settings))
      .andThen(_ => writeMappings(StepMappings(plan.steps.toChildren, plan.steps.roots)))
      .andThen(_ => acquireStepsDirectory())
      .andThen(_.write(plan.steps.nodes.values))
      .andThen(_ =>
        if (plan.completion == Completion.none) EventStream.fromValue(Right(()), emitOnce = true)
        else writeCompletion(plan.completion)
      )
  }
  
  /** @param includeDamaged whether files that can't be parsed are included, as the bytes they hold.
    *                       Any file that the browser can't read at all is then a failure. Otherwise,
    *                       a step that can't be read or parsed is left out, and any other file that
    *                       can't be is a failure. */
  def fetch(includeDamaged: Boolean): EventStream[Either[FileSystemError, PlanExport]] =
    EncodedFile.read(underlying, metadataFileName, includeDamaged).andThen(metadata =>
      EncodedFile.read(underlying, settingsFileName, includeDamaged).andThen(settings =>
        EncodedFile.read(underlying, parentChildMappingsFileName, includeDamaged).andThen(mappings =>
          acquireStepsDirectory()
            .andThen(_.fetch(includeDamaged))
            .andThen(steps =>
              readCompletionIfPossible[Encoding]().map(_.map(PlanExport(metadata, settings, mappings, steps, _)))
            )
        )
      )
    )

  /** Reads the plan, reporting how many of its steps have been read as it goes. The first
    * report, before any steps are read, is how the total becomes known. */
  def readPlan(
    onProgress: (stepsRead: Int, totalSteps: Int) => Unit
  ): EventStream[Either[FileSystemError, Plan]] =
    readMetadata().andThen(metadata =>
      readSettings().andThen(settings =>
        readMappings().andThen(mappings =>
          acquireStepsDirectory()
            .andThen { steps =>
              val ids = mappings.toChildren.keySet
              var stepsRead = 0
              onProgress(stepsRead, ids.size)
              steps.read(ids, () => { stepsRead += 1; onProgress(stepsRead, ids.size) })
            }
            .andThen(steps =>
              readCompletionIfPossible[Completion]().map(_.map(completion =>
                Plan(
                  metadata.name,
                  Forest.from(steps, mappings.toChildren, mappings.roots),
                  settings,
                  completion.getOrElse(Completion.none)
                )
              ))
            )
        )
      )
    )
  
  /** Rewriting the metadata records when the plan was changed */
  def applyUpdate(update: StepUpdates | Plan.Settings | Rename | CompletionUpdate): EventStream[Either[FileSystemError, ?]] =
    update match {
      case StepUpdates(updates) => applyStepUpdates(updates).andThen(_ => touchMetadata())
      case settings: Plan.Settings => writeSettings(settings).andThen(_ => touchMetadata())
      case Rename(name) => writeMetadata(PlanMetadata(name))
      case update: CompletionUpdate => applyCompletionUpdate(update)
    }

  private def applyCompletionUpdate(update: CompletionUpdate): EventStream[Either[FileSystemError, ?]] =
    readCompletion[Completion]().andThen { saved =>
      val before = saved.getOrElse(Completion.none)
      val after = update.applyTo(before)
      if (after == before) EventStream.fromValue(Right(()), emitOnce = true)
      else writeCompletion(after)
    }

  private def touchMetadata(): EventStream[Either[FileSystemError, ?]] =
    readMetadata().andThen(old => writeMetadata(PlanMetadata(old.name)))

  /** Applies the updates with at most one read and write of the step mappings. So that an
    * interrupted batch never leaves the mappings referring to a missing step, step files are
    * written before the mappings and only removed after them. */
  private def applyStepUpdates(updates: List[Forest.Update[Step.ID, Step]]): EventStream[Either[FileSystemError, ?]] = {
    // Only the last version of each step needs writing, and a step that's removed doesn't
    val (written, removed) = updates.foldLeft((Map.empty[Step.ID, Step], Set.empty[Step.ID])) {
      case ((written, removed), Update.AddNode(id, data)) => (written + (id -> data), removed - id)
      case ((written, removed), Update.UpdateData(id, data)) => (written + (id -> data), removed - id)
      case ((written, removed), Update.RemoveNode(id)) => (written - id, removed + id)
      case (acc, _) => acc
    }
    val changesStructure = updates.exists {
      case _: Update.UpdateData[?, ?] => false
      case _ => true
    }

    acquireStepsDirectory().andThen(steps =>
      steps
        .write(written.values)
        .andThen(_ =>
          if (changesStructure) updateMappings(updates.foldLeft(_)(applyToMappings))
          else EventStream.fromValue(Right(()), emitOnce = true)
        )
        .andThen(_ => steps.remove(removed))
    )
  }

  private def applyToMappings(mappings: StepMappings, update: Forest.Update[Step.ID, Step]): StepMappings =
    update match {
      case Update.AddNode(id, _) =>
        mappings.copy(
          toChildren = mappings.toChildren + (id -> List.empty),
          roots = mappings.roots :+ id
        )

      case Update.RemoveNode(id) =>
        mappings.copy(
          toChildren = mappings.toChildren - id,
          roots = mappings.roots.filterNot(_ == id)
        )

      case Update.AddLink(child, parent) =>
        mappings.copy(
          toChildren = mappings.toChildren + (parent -> (mappings.toChildren.getOrElse(parent, List.empty) :+ child)),
          roots = mappings.roots.filterNot(_ == child)
        )

      case Update.RemoveLink(child, parent) =>
        mappings.copy(
          toChildren = mappings.toChildren + (parent -> mappings.toChildren.getOrElse(parent, List.empty).filterNot(_ == child)),
          roots = mappings.roots :+ child
        )

      case Update.UpdateData(_, _) =>
        mappings

      case Update.Reorder(children, Some(parent)) =>
        mappings.copy(toChildren = mappings.toChildren + (parent -> children))

      case Update.Reorder(roots, None) =>
        mappings.copy(roots = roots)
    }

  private def updateMappings(f: StepMappings => StepMappings): EventStream[Either[FileSystemError, ?]] =
    readMappings().andThen(mappings => writeMappings(f(mappings)))

  def deleteContents(): EventStream[Either[UnexpectedFileSystemError, Unit]] =
    underlying
      .removeDirectory(stepsDirectoryName)
      .andThen(_ => underlying.removeFile(parentChildMappingsFileName))
      .andThen(_ => underlying.removeFile(settingsFileName))
      .andThen(_ => underlying.removeFile(completionFileName))
      .andThen(_ => underlying.removeFile(metadataFileName))

  private def acquireStepsDirectory(): EventStream[Either[FileSystemError, StepsDirectory[T]]] =
    underlying
      .acquireSubDirectory(stepsDirectoryName)
      .map(_.map(StepsDirectory(_)))
}
