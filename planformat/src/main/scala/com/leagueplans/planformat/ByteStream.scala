package com.leagueplans.planformat

import org.scalajs.dom.{CompressionFormat, DecompressionStream, ReadableStream, ReadableStreamReader}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js.Thenable.Implicits.thenable2future
import scala.scalajs.js.typedarray.{Int8Array, TA2AB, Uint8Array}

object ByteStream {
  final class TooLong(val maxBytes: Int) extends Exception(s"There are more than $maxBytes bytes")

  /** Whether data starting with these bytes is gzipped. Gzip streams open with `1f 8b`. */
  def isGzip(header: Array[Byte]): Boolean =
    header.length >= 2 && header(0) == 0x1f.toByte && header(1) == 0x8b.toByte

  def gunzip(stream: ReadableStream[Uint8Array]): ReadableStream[Uint8Array] =
    stream.pipeThrough[Uint8Array](new DecompressionStream(CompressionFormat.gzip))

  /** Reads a stream to its end. It fails with [[TooLong]] as soon as there are more than `maxBytes`,
    * rather than after they've filled the memory, as a small gzipped file can hold gigabytes. */
  def readAll(stream: ReadableStream[Uint8Array], maxBytes: Int)(using ExecutionContext): Future[Array[Byte]] =
    readAll(stream.getReader(), maxBytes, chunks = List.empty, size = 0)

  private def readAll(
    reader: ReadableStreamReader[Uint8Array],
    maxBytes: Int,
    chunks: List[Uint8Array],
    size: Int
  )(using ExecutionContext): Future[Array[Byte]] =
    reader.read().flatMap { chunk =>
      if (chunk.done)
        Future.successful(concat(chunks.reverse, size))
      else if (size + chunk.value.length > maxBytes)
        reader.cancel().transformWith(_ => Future.failed(TooLong(maxBytes)))
      else
        readAll(reader, maxBytes, chunk.value :: chunks, size + chunk.value.length)
    }

  private def concat(chunks: List[Uint8Array], size: Int): Array[Byte] = {
    val output = new Uint8Array(size)
    chunks.foldLeft(0) { (offset, chunk) =>
      output.set(chunk, offset)
      offset + chunk.length
    }
    new Int8Array(output.buffer).toArray
  }
}
