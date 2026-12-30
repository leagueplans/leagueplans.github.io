package com.leagueplans.uicommon.wrappers.opfs

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.codec.parsing.ParsingFailure as PFailure
import com.leagueplans.uicommon.utils.dom.DOMException

object FileSystemError {
  /** Why something couldn't be made or written to. Making a file or directory takes up space too, even
    * before anything is written to it. */
  private[opfs] def toWriteError(name: String, cause: Throwable): FileSystemError =
    cause match {
      case DOMException.QuotaExceeded(_) => StorageQuotaExceeded
      case DOMException.NoModificationAllowed(_) => UnableToAcquireFileLock(name)
      case _ => UnexpectedFileSystemError(cause)
    }
}

enum FileSystemError {
  /** The browser won't let the site store anything, such as in a private window */
  case AccessRefused(cause: Throwable)
  case DecodingError(fileName: String, cause: DecodingFailure)
  case FileDoesNotExist(name: String)
  case InvalidDirectoryName(name: String)
  case InvalidFileName(name: String)
  case PartialFileRead(name: String, bytesRead: Int, bytesLost: Int)
  case PartialFileWrite(name: String, bytesWritten: Int, bytesLost: Int)
  case ParsingFailure(fileName: String, cause: PFailure)
  case StorageQuotaExceeded
  case UnableToAcquireFileLock(name: String)
  case UnexpectedFileSystemError(cause: Throwable)
}
