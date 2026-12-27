package com.leagueplans.ui.storage.opfs

import com.leagueplans.codec.Encoding
import com.leagueplans.uicommon.wrappers.opfs.FileSystemError.{DecodingError, ParsingFailure}
import com.leagueplans.uicommon.wrappers.opfs.{DirectoryHandleLike, FileSystemError}
import com.raquo.airstream.core.EventStream

/** Reads files to be passed on, rather than for what's in them */
private object EncodedFile {
  /** @param includeDamaged whether a file that can't be parsed is given as the bytes it holds,
    *                       rather than as a failure */
  def read[T : DirectoryHandleLike](
    directory: T,
    name: String,
    includeDamaged: Boolean
  ): EventStream[Either[FileSystemError, Encoding]] =
    directory.read[Encoding](name).flatMapSwitch {
      case Left(_: (ParsingFailure | DecodingError)) if includeDamaged =>
        directory.readBytes(name).map(_.map(Encoding.Len(_)))
      case result =>
        EventStream.fromValue(result, emitOnce = true)
    }
}
