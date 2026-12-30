package com.leagueplans.uicommon.wrappers.opfs

import com.raquo.airstream.core.EventStream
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

  /** What happens when the given operation, and nothing else, finds that there's no space left */
  private def whenFull[T](operation: String)(
    f: DirectoryHandle => EventStream[Either[FileSystemError, T]]
  ): Future[Either[FileSystemError, T]] = {
    val scope = FakeFileSystem().open((attempted, _) =>
      if (attempted == operation) FakeFileSystem.Outcome.Fail("QuotaExceededError")
      else FakeFileSystem.Outcome.Succeed
    )
    scope.navigator.storage.getDirectory().flatMap { root =>
      val result = Promise[Either[FileSystemError, T]]()
      f(DirectoryHandle(root)).foreach(result.success)(using new ManualOwner)
      result.future
    }
  }

  "DirectoryHandle" - {
    "says that there's no space left" - {
      // A new file is made before it's written to, and either can be what doesn't fit
      List("getFileHandle", "createWritable", "write", "close").foreach { operation =>
        s"when saving a file fails at $operation" in {
          whenFull(operation)(_.replaceFileContent("a.bin", "contents"))
            .map(_ shouldEqual Left(FileSystemError.StorageQuotaExceeded))
        }
      }

      "when a directory can't be made" in {
        whenFull("getDirectoryHandle")(_.acquireSubDirectory("a").map(_.map(_ => ())))
          .map(_ shouldEqual Left(FileSystemError.StorageQuotaExceeded))
      }
    }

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
