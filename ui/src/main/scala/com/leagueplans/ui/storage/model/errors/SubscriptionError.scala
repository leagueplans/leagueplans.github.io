package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

enum SubscriptionError(val plain: String, val detail: Option[String]) extends StorageError {
  case LockUnavailable(details: String) extends SubscriptionError(
    "The planner couldn't make sure that no other version of the site is changing the plan. Try reloading the page.",
    Some(s"Plan lock: $details")
  )
  case FileSystem(error: FileSystemError) extends SubscriptionError(error.plain, error.detail)
  case Cancelled extends SubscriptionError("Loading the plan was cancelled", None)

  override def message: String =
    this match {
      case FileSystem(error) => error.message
      case _ => super.message
    }
}

object SubscriptionError {
  given Encoder[SubscriptionError] = Encoder.derived
  given Decoder[SubscriptionError] = Decoder.derived
}
