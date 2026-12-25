package com.leagueplans.ui.dom.plans.form

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.planformat.ByteStream
import com.raquo.airstream.core.EventStream
import org.scalajs.dom.Blob
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.scalajs.js.typedarray.{Int8Array, TA2AB}
import scala.util.Success

/** Reads plan files, which are either gzipped (`.plan.gz`) or not (`.plan`) */
object PlanFileReader {
  // The largest plan we know of is about 280 KB decompressed
  private val maxDecompressedBytes = 10 * 1024 * 1024

  final class TooLarge(maxBytes: Int)
    extends Exception(s"The file is larger than ${maxBytes / 1024 / 1024} MB once decompressed")

  def apply[T : Decoder](file: Blob): EventStream[Either[Throwable, T]] =
    EventStream.fromFuture(
      read(file, maxDecompressedBytes).transform(result =>
        Success(result.toEither.flatMap(Decoder.decodeMessage[T]))
      ),
      emitOnce = true
    )

  /** Reads the file, decompressing it if it's gzipped. Either way, the file fails once it has
    * more than `maxBytes` of content, rather than after it has filled the tab's memory.
    */
  private[form] def read(file: Blob, maxBytes: Int): Future[Array[Byte]] =
    file.slice(0, 2).arrayBuffer().toFuture.flatMap { header =>
      val isGzip = ByteStream.isGzip(new Int8Array(header).toArray)
      ByteStream.readAll(if (isGzip) ByteStream.gunzip(file.stream()) else file.stream(), maxBytes)
    }.recoverWith { case tooLong: ByteStream.TooLong => Future.failed(TooLarge(tooLong.maxBytes)) }
}
