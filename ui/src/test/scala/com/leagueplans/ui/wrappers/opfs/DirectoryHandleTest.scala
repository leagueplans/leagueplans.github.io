package com.leagueplans.uicommon.wrappers.opfs

import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js.Thenable.Implicits.thenable2future

final class DirectoryHandleTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private def listFiles(names: String*): Future[Either[FileSystemError, List[String]]] = {
    val files = FakeFileSystem()
    names.foreach(files.add(_, Array.empty))
    files.open().navigator.storage.getDirectory().flatMap { root =>
      val listed = Promise[Either[FileSystemError, List[String]]]()
      DirectoryHandle(root).listFiles().foreach(listed.success)(using new ManualOwner)
      listed.future
    }
  }

  "DirectoryHandle" - {
    "listing files" - {
      "gives each file's name" in {
        listFiles("a.bin", "b.bin").map(_ shouldEqual Right(List("a.bin", "b.bin")))
      }

      "gives a file that's part way through being replaced once, by its own name" in {
        listFiles("a.bin", "a.bin.tmp", "b.bin.tmp").map(_ shouldEqual Right(List("a.bin", "b.bin")))
      }

      "leaves out the files that Chrome leaves behind from interrupted writes" in {
        listFiles("a.bin", "a.bin.tmp.crswap", "b.bin.crswap").map(_ shouldEqual Right(List("a.bin")))
      }
    }
  }
}
