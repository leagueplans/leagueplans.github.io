package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

enum DeletionError(val plain: String, val detail: Option[String]) extends StorageError {
  case PlanOpenInAnotherWindow extends DeletionError("This plan is open in another tab. Close it there, then try again.", None)
  case FileSystem(error: FileSystemError) extends DeletionError(error.plain, error.detail)
  case LockUnavailable(details: String) extends DeletionError(
    "The planner couldn't check whether the plan is open in another tab. Close any others, then try again.",
    Some(s"Plan lock: $details")
  )

  override def message: String =
    this match {
      case FileSystem(error) => error.message
      case _ => super.message
    }
}

object DeletionError {
  given Encoder[DeletionError] = Encoder.derived
  given Decoder[DeletionError] = Decoder.derived
}
