package com.leagueplans.ui.storage.worker

import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.storage.model.{CompletionUpdate, PlanExport, PlanID, PlanList, Rename, StepUpdates}
import com.leagueplans.ui.storage.model.errors.FileSystemError as UIError
import com.leagueplans.ui.storage.opfs.{PlansDirectory, RootDirectory}
import com.leagueplans.ui.storage.worker.PlanStorage.convert
import com.leagueplans.uicommon.wrappers.opfs.{DirectoryHandle, FileSystemError as OPFSError}
import com.leagueplans.uicommon.wrappers.workers.WorkerScope
import com.raquo.airstream.core.EventStream

import scala.scalajs.js

private object PlanStorage {
  private[worker] def convert(error: OPFSError): UIError =
    error match {
      case OPFSError.AccessRefused(cause) => UIError.Refused(describe(cause))
      case OPFSError.DecodingError(name, cause) => UIError.Damaged(s"$name: ${cause.getMessage}")
      case OPFSError.ParsingFailure(name, cause) => UIError.Damaged(s"$name: ${cause.getMessage}")
      case OPFSError.FileDoesNotExist(name) => UIError.Missing(s"$name doesn't exist")
      case OPFSError.UnableToAcquireFileLock(name) => UIError.InUse(s"$name is locked")
      case OPFSError.StorageQuotaExceeded => UIError.OutOfSpace
      case OPFSError.InvalidDirectoryName(name) => UIError.Unexpected(s"Invalid directory name [$name]")
      case OPFSError.InvalidFileName(name) => UIError.Unexpected(s"Invalid file name [$name]")
      case OPFSError.PartialFileRead(name, read, lost) =>
        UIError.Unexpected(s"$name: read $read bytes, but not the other $lost")
      case OPFSError.PartialFileWrite(name, written, lost) =>
        UIError.Unexpected(s"$name: wrote $written bytes, but not the other $lost")
      case OPFSError.UnexpectedFileSystemError(cause) => UIError.Unexpected(describe(cause))
    }

  private def describe(cause: Throwable): String =
    cause match {
      // The browser's own name for the error and its message, such as "NotReadableError: ..."
      case js.JavaScriptException(error) => error.toString
      case other => s"${other.getClass.getName}: ${other.getMessage}"
    }
}

/** Reads and writes plans in the OPFS. Requests must not overlap, so the coordinator
  * waits for each to finish before starting the next. */
private final class PlanStorage(scope: WorkerScope) {
  private var plansDirectory: Option[PlansDirectory[DirectoryHandle]] = None

  def listPlans(): EventStream[Either[UIError, PlanList]] =
    withDirectory(_.listPlans())

  def create(metadata: PlanMetadata, plan: Plan): EventStream[Either[UIError, PlanID]] =
    withDirectory(_.create(metadata, plan))

  def fetch(planID: PlanID, includeDamaged: Boolean): EventStream[Either[UIError, PlanExport]] =
    withDirectory(_.fetch(planID, includeDamaged))

  def read(
    planID: PlanID,
    onProgress: (stepsRead: Int, totalSteps: Int) => Unit
  ): EventStream[Either[UIError, Plan]] =
    withDirectory(_.read(planID, onProgress))

  def applyUpdate(planID: PlanID, update: StepUpdates | Plan.Settings | Rename | CompletionUpdate): EventStream[Either[UIError, ?]] =
    withDirectory(_.applyUpdate(planID, update))

  def delete(planID: PlanID): EventStream[Either[UIError, ?]] =
    withDirectory(_.delete(planID))

  private def withDirectory[T](
    f: PlansDirectory[DirectoryHandle] => EventStream[Either[OPFSError, T]]
  ): EventStream[Either[UIError, T]] =
    getPlansDirectory().flatMapSwitch {
      case Left(error) => EventStream.fromValue(Left(convert(error)), emitOnce = true)
      case Right(directory) => f(directory).map(_.left.map(convert))
    }

  // A failed attempt isn't remembered, so the next request will try again
  private def getPlansDirectory(): EventStream[Either[OPFSError, PlansDirectory[DirectoryHandle]]] =
    plansDirectory match {
      case Some(directory) =>
        EventStream.fromValue(Right(directory), emitOnce = true)
      case None =>
        RootDirectory.from(scope).map(_.map { root =>
          plansDirectory = Some(root.plans)
          root.plans
        })
    }
}
