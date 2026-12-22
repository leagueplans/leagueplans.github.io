package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

enum FileSystemError(val message: String) {
  case Decoding(override val message: String) extends FileSystemError(message)
  case OutOfSpace extends FileSystemError("Not enough space left in the file system")
  case Unexpected(override val message: String) extends FileSystemError(message)
  case Refused extends FileSystemError(
    "This browser isn't letting the planner save plans. If this is a private window, try a normal one."
  )
}

object FileSystemError {
  given Encoder[FileSystemError] = Encoder.derived
  given Decoder[FileSystemError] = Decoder.derived
}
