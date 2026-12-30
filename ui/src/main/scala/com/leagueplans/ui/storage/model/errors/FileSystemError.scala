package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder

enum FileSystemError(val plain: String, val detail: Option[String]) extends StorageError {
  case Damaged(what: String) extends FileSystemError(
    "Some saved data can't be read. It may be damaged, or from a newer version of the site, so try reloading the page.",
    Some(what)
  )

  case Missing(what: String) extends FileSystemError(
    "Some saved data is missing. It may have been deleted in another tab, or cleared by the browser.",
    Some(what)
  )

  case InUse(what: String) extends FileSystemError(
    "Some saved data is in use. Close any other tabs that have the planner open, then try again.",
    Some(what)
  )

  case OutOfSpace extends FileSystemError(
    "There isn't enough space left to save plans. Free up some space on your computer, then reload the page.",
    None
  )

  case Refused(cause: String) extends FileSystemError(
    "This browser isn't letting the planner save plans. If this is a private window, try a normal one.",
    Some(cause)
  )

  case Unexpected(what: String) extends FileSystemError(
    "The browser's storage didn't work as it should. Try reloading the page.",
    Some(what)
  )

  override def message: String =
    this match {
      // What the player can do is all there is to know, so the cause is only for the console
      case Refused(_) => plain
      case _ => super.message
    }
}

object FileSystemError {
  given Encoder[FileSystemError] = Encoder.derived
  given Decoder[FileSystemError] = Decoder.derived
}
