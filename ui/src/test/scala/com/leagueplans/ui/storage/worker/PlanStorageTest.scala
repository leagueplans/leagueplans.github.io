package com.leagueplans.ui.storage.worker

import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.codec.parsing.ParsingFailure as CParsingFailure
import com.leagueplans.ui.storage.model.errors.FileSystemError as UIError
import com.leagueplans.uicommon.wrappers.opfs.{FileEncoding, FileSystemError as OPFSError}
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

final class PlanStorageTest extends AnyFreeSpec with Matchers {
  private val browserError = js.JavaScriptException(
    js.Dynamic.newInstance(js.Dynamic.global.DOMException)("The file couldn't be read", "NotReadableError")
  )
  private val parsing: CParsingFailure =
    Decoder.decodeMessage[FileEncoding](Array[Byte](3)) match {
      case Left(failure: CParsingFailure) => failure
      case other => fail(s"Not a parsing failure: $other")
    }

  "PlanStorage" - {
    "says what went wrong in plain words, with the file and the original error to diagnose it from" - {
      def test(error: OPFSError, plain: String, detail: Option[String]): Assertion = {
        val converted = PlanStorage.convert(error)
        converted.plain should startWith(plain)
        converted.detail shouldEqual detail
        // It reaches the page in a message from the worker
        Decoder.decodeMessage[UIError](Encoder.encode(converted).getBytes) shouldEqual Right(converted)
      }

      "a file that can't be decoded" in
        test(OPFSError.DecodingError("settings.bin", DecodingFailure("No data")), "Some saved data can't be read.", Some("settings.bin: No data"))
      "a file that can't be parsed" in
        test(OPFSError.ParsingFailure("settings.bin", parsing), "Some saved data can't be read.", Some(s"settings.bin: ${parsing.getMessage}"))
      "a missing file" in
        test(OPFSError.FileDoesNotExist("settings.bin"), "Some saved data is missing.", Some("settings.bin doesn't exist"))
      "a locked file" in
        test(OPFSError.UnableToAcquireFileLock("settings.bin"), "Some saved data is in use.", Some("settings.bin is locked"))
      "a full disk" in
        test(OPFSError.StorageQuotaExceeded, "There isn't enough space left", None)
      "storage that's refused" in
        test(OPFSError.AccessRefused(browserError), "This browser isn't letting", Some("NotReadableError: The file couldn't be read"))
      "an error from the browser" in
        test(OPFSError.UnexpectedFileSystemError(browserError), "The browser's storage didn't work", Some("NotReadableError: The file couldn't be read"))
      "an error of our own" in
        test(OPFSError.UnexpectedFileSystemError(RuntimeException("oops")), "The browser's storage didn't work", Some("java.lang.RuntimeException: oops"))
      "an invalid file name" in
        test(OPFSError.InvalidFileName("a/b"), "The browser's storage didn't work", Some("Invalid file name [a/b]"))
      "an invalid directory name" in
        test(OPFSError.InvalidDirectoryName("a/b"), "The browser's storage didn't work", Some("Invalid directory name [a/b]"))
      "part of a file read" in
        test(OPFSError.PartialFileRead("a.bin", 3, 4), "The browser's storage didn't work", Some("a.bin: read 3 bytes, but not the other 4"))
      "part of a file written" in
        test(OPFSError.PartialFileWrite("a.bin", 3, 4), "The browser's storage didn't work", Some("a.bin: wrote 3 bytes, but not the other 4"))
    }
  }
}
