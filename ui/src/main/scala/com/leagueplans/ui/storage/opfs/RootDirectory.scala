package com.leagueplans.ui.storage.opfs

import com.leagueplans.uicommon.utils.airstream.JsPromiseOps.asObservable
import com.leagueplans.uicommon.wrappers.opfs.FileSystemError.UnexpectedFileSystemError
import com.leagueplans.uicommon.wrappers.opfs.{DirectoryHandle, FileSystemError}
import com.leagueplans.uicommon.wrappers.workers.WorkerScope
import com.raquo.airstream.core.EventStream

import scala.util.{Failure, Success}

object RootDirectory {
  def from(scope: WorkerScope): EventStream[Either[FileSystemError, RootDirectory[DirectoryHandle]]] =
    scope.navigator.storage.getDirectory().asObservable
      .recoverToTry
      .flatMapSwitch {
        case Success(root) => DirectoryHandle(root).acquireSubDirectory("plans")
        // Browsers can refuse, such as in a private window or when they're set to block site data
        case Failure(error) => EventStream.fromValue(Left(UnexpectedFileSystemError(error)), emitOnce = true)
      }
      .map(_.map(plans => RootDirectory(PlansDirectory(plans))))
}

final class RootDirectory[T](val plans: PlansDirectory[T])
