package com.leagueplans.shareworker

import com.leagueplans.codec.FieldNumber
import com.leagueplans.codec.parsing.Parser
import com.leagueplans.planformat.{ByteStream, PlanMetadata}
import org.scalajs.dom.Blob

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.typedarray.AB2TA

/** A plan that someone has asked to share, as the gzipped file that the app would download */
final class SharedPlan private(val file: Array[Byte], val metadata: PlanMetadata)

object SharedPlan {
  // The largest plan we know of is about 280 KB, or 120 KB gzipped
  val maxFileBytes: Int = 512 * 1024
  private val maxDecompressedBytes = 2 * 1024 * 1024

  // The position of `metadata` in the app's PlanExport
  private val metadataField = FieldNumber(0)

  enum Rejection {
    case TooLarge, NotAPlan
  }

  /** Checks that a file is a plan, so that this can't be used to share files of any kind.
    *
    * That means that it's all in the format plans are saved in, and says it's a plan of a version that we
    * know. What each step holds isn't checked, as it would take too long. The app checks that when it
    * opens the plan, and has to anyway.
    */
  def from(file: Array[Byte])(using ExecutionContext): Future[Either[Rejection, SharedPlan]] =
    if (!ByteStream.isGzip(file))
      Future.successful(Left(Rejection.NotAPlan))
    else
      ByteStream
        .readAll(ByteStream.gunzip(new Blob(js.Array(file.toTypedArray)).stream()), maxDecompressedBytes)
        .map(contents => readMetadata(contents).map(SharedPlan(file, _)).toRight(Rejection.NotAPlan))
        .recover {
          case _: ByteStream.TooLong => Left(Rejection.TooLarge)
          case _: js.JavaScriptException => Left(Rejection.NotAPlan) // It couldn't be decompressed
        }

  private def readMetadata(contents: Array[Byte]): Option[PlanMetadata] =
    for {
      _ <- Parser.validateMessage(contents).toOption
      values <- Parser.parseField(contents, metadataField).toOption
      encoded <- Option.when(values.size == 1)(values.head)
      metadata <- encoded.as[PlanMetadata].toOption
    } yield metadata
}
