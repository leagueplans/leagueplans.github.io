package com.leagueplans.uicommon.facades.opfs

import org.scalajs.dom.File

import scala.scalajs.js

@js.native
// https://fs.spec.whatwg.org/#api-filesystemfilehandle
trait FileSystemFileHandle extends FileSystemHandle {
  def getFile(): js.Promise[File] = js.native
  
  def createSyncAccessHandle(): js.Promise[FileSystemSyncAccessHandle] = js.native
  
  // Note:
  // MDN currently suggests this method is not widely supported, and that's somewhat
  // true from my research. However, it does seem to be supported for the OPFS in
  // desktop firefox, chrome, edge, and safari. Here's a GitHub issue which includes
  // a test case demonstrating this:
  // https://github.com/mdn/browser-compat-data/issues/20341
  //
  // Here's an issue advocating wider adoption to other file systems:
  // https://github.com/whatwg/fs/pull/10
  // The author of this issue is a Chrome developer, who mentions they added support
  // for OPFS moves in this comment:
  // https://github.com/whatwg/fs/pull/10#issuecomment-1385992738
  //
  // Other browsers also take a new name alone, but Safari's engine refuses that with a TypeError, so
  // always give the directory, even if it's the one that the file is already in
  def move(directory: FileSystemDirectoryHandle, newEntryName: String): js.Promise[Unit] = js.native

  def createWritable(
    options: js.UndefOr[FileSystemCreateWritableOptions]
  ): js.Promise[FileSystemWritableFileStream] = js.native
}
