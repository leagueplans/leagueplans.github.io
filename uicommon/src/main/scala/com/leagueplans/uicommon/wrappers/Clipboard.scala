package com.leagueplans.uicommon.wrappers

import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.codec.parsing.ParsingFailure
import com.leagueplans.uicommon.facades.clipboard.ClipboardItem
import com.leagueplans.uicommon.utils.dom.DOMException
import org.scalajs.dom
import org.scalajs.dom.{Blob, BlobPropertyBag, console, window, Clipboard as Facade}

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.typedarray.{AB2TA, Int8Array, TA2AB}

object Clipboard {
  def apply[T : {Decoder, Encoder}](
    contentType: String,
    decode: Decoder[T] ?=> Array[Byte] => Either[ParsingFailure | DecodingFailure, T]
  ): Clipboard[T] =
    new Clipboard(window.navigator.clipboard, contentType, decode)
    
  enum Operation {
    case Cut, Copy
  }
  
  object Operation {
    given Encoder[Operation] = Encoder.derived
    given Decoder[Operation] = Decoder.derived
  }
}

final class Clipboard[T : {Decoder, Encoder}](
  underlying: Facade,
  contentType: String,
  decode: Decoder[T] ?=> Array[Byte] => Either[ParsingFailure | DecodingFailure, T]
) {
  private val transferType =
    s"web application/$contentType-encoded"

  /** Browsers that can store plans don't all have `ClipboardItem`, or a way to ask what it
    * supports, so both are looked for before they're used */
  def isSupported: Boolean = {
    val item = js.Dynamic.global.globalThis.ClipboardItem
    js.typeOf(item) == "function" &&
      js.typeOf(item.supports) == "function" &&
      ClipboardItem.supports(transferType)
  }

  def write(data: T): js.Promise[Unit] = {
    val byteBuffer = data.encoded.getBytes.toTypedArray
    val blobParts = Array(byteBuffer).toJSArray
    val blob = new Blob(blobParts, new BlobPropertyBag { `type` = transferType })
    val item = dom.ClipboardItem(Map(transferType -> js.Promise.resolve(blob)).toJSDictionary)
    underlying.write(Array(item).toJSArray)
  }

  /** What's on the clipboard, or None if it isn't one of these. If it is, but can't be read, such as one
    * that another version of the site put there, the error says why. The promise rejects if the browser
    * won't let the page look. */
  def read(): js.Promise[Option[Either[ParsingFailure | DecodingFailure, T]]] =
    js.async(
      try {
        val items = js.await(underlying.read())
        items.headOption match {
          case None => None
          case Some(item) =>
            val blob = js.await(item.getType(transferType))
            val buffer = js.await(blob.arrayBuffer())
            Some(decode(Int8Array(buffer).toArray))
        }
      } catch {
        case refused @ DOMException.NotAllowed(_) =>
          throw refused
        case error: Throwable =>
          console.warn("Failed to read clipboard", error)
          None
      }
    )
}
