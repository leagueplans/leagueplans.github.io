package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

enum UpdateError(val plain: String, val detail: Option[String]) extends StorageError {
  case FileSystem(error: FileSystemError) extends UpdateError(error.plain, error.detail)
  case OutOfSync extends UpdateError("This page missed a change that was made to the plan in another tab.", None)

  override def message: String =
    this match {
      case FileSystem(error) => error.message
      case _ => super.message
    }
}

object UpdateError {
  given Encoder[UpdateError] = Encoder.derived
  given Decoder[UpdateError] = Decoder.derived
}
