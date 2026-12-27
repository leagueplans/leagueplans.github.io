package com.leagueplans.ui.storage.opfs

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.plan.{Plan, Step}
import com.leagueplans.ui.storage.model.{PlanExport, PlanMetadata, Rename, StepMappings, StepUpdates}
import com.leagueplans.ui.storage.opfs.PlanDirectory.*
import com.leagueplans.uicommon.utils.airstream.EventStreamOps.andThen
import com.leagueplans.uicommon.wrappers.opfs.FileSystemError.*
import com.leagueplans.uicommon.wrappers.opfs.{DirectoryHandleLike, FileSystemError}
import com.raquo.airstream.core.EventStream

object PlanDirectory {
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

  /** Until December 2026, updating or copying a plan could lose a root whose file couldn't be read,
    * along with its list of substeps, but keep its place in the list of roots. Those plans open
    * without the root, rather than being refused for a missing step. */
  private def withoutLostRoots(mappings: StepMappings): EventStream[Either[FileSystemError, StepMappings]] =
    if (mappings.roots.forall(mappings.toChildren.contains))
      EventStream.fromValue(Right(mappings), emitOnce = true)
    else
      acquireStepsDirectory().andThen(_.list()).map(_.map(saved =>
        mappings.copy(roots = mappings.roots.filter(id => mappings.toChildren.contains(id) || saved.contains(id)))
      ))

  private def writeMappings(mappings: StepMappings): EventStream[Either[FileSystemError, ?]] =
    underlying.replaceFileContent(parentChildMappingsFileName, mappings)

  def create(metadata: PlanMetadata, plan: Plan): EventStream[Either[FileSystemError, ?]] = {
    writeMetadata(metadata)
      .andThen(_ => writeSettings(plan.settings))
      .andThen(_ => writeMappings(StepMappings(plan.steps.toChildren, plan.steps.roots)))
      .andThen(_ => acquireStepsDirectory())
      .andThen(_.write(plan.steps.nodes.values))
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
            .map(_.map(steps => PlanExport(metadata, settings, mappings, steps)))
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
            .map(_.map(steps =>
              Plan(metadata.name, Forest.from(steps, mappings.toChildren, mappings.roots), settings)
            ))
        )
      )
    )
  
  /** Rewriting the metadata records when the plan was changed */
  def applyUpdate(update: StepUpdates | Plan.Settings | Rename): EventStream[Either[FileSystemError, ?]] =
    update match {
      case StepUpdates(updates) => applyStepUpdates(updates).andThen(_ => touchMetadata())
      case settings: Plan.Settings => writeSettings(settings).andThen(_ => touchMetadata())
      case Rename(name) => writeMetadata(PlanMetadata(name))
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
      .andThen(_ => underlying.removeFile(metadataFileName))

  private def acquireStepsDirectory(): EventStream[Either[FileSystemError, StepsDirectory[T]]] =
    underlying
      .acquireSubDirectory(stepsDirectoryName)
      .map(_.map(StepsDirectory(_)))
}
