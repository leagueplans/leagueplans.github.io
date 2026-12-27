package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.ui.storage.migrations.MigrationError
import com.leagueplans.ui.storage.model.PlanID

object StoredPlanError {
  private val notUpdated =
    "This plan was made with an older version of the site, and couldn't be brought up to date."

  /** For a plan made with another version of the site, that couldn't be brought up to date */
  def migrating(error: MigrationError): StoredPlanError =
    error match {
      case MigrationError.FromNewerVersion =>
        StoredPlanError("This plan was made with a newer version of the site. Reload the page, then try again.", None)
      case MigrationError.NotDownloaded(cause) =>
        StoredPlanError(s"$notUpdated Reload the page, then try again.", Some(cause))
      case _ => outdated(error.message)
    }

  // Reloading the page can't help with this
  private def outdated(what: String): StoredPlanError =
    StoredPlanError(notUpdated, Some(what))

  /** What to tell the player when a plan that's just been read from storage can't be updated. Storage's
    * own errors have already been recorded in the console, and this records the rest. */
  def updating(error: DecodingFailure | MigrationError | FileSystemError, plan: PlanID): StorageError =
    error match {
      case error: FileSystemError => error
      case error: DecodingFailure => logged(outdated(error.getMessage), "update", plan)
      case error: MigrationError => logged(migrating(error), "update", plan)
    }

  /** As [[updating]], for a plan that can't be copied. Open plans are always up to date. */
  def copying(error: DecodingFailure | MigrationError | FileSystemError, plan: PlanID): StorageError =
    error match {
      case error: FileSystemError => error
      case error: DecodingFailure => logged(FileSystemError.Damaged(error.getMessage), "copy", plan)
      case error: MigrationError => logged(migrating(error), "copy", plan)
    }

  private def logged(error: StorageError, action: String, plan: PlanID): StorageError = {
    error.log(s"$action plan [$plan]")
    error
  }
}

/** Why a plan that could be read from storage still couldn't be used */
final case class StoredPlanError(plain: String, detail: Option[String]) extends StorageError
