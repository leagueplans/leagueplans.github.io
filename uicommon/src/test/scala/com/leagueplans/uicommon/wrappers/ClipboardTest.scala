package com.leagueplans.uicommon.wrappers

import com.leagueplans.codec.decoding.Decoder
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

final class ClipboardTest extends AnyFreeSpec with Matchers {
  private val clipboard =
    new Clipboard[String](underlying = null, contentType = "test", bytes => Decoder.decodeMessage(bytes))

  /** Runs a test in a page whose `ClipboardItem` is the one given */
  private def withClipboardItem(item: js.Any)(test: => Assertion): Assertion = {
    val global = js.Dynamic.global.globalThis
    val original = global.ClipboardItem
    global.ClipboardItem = item
    try test finally global.ClipboardItem = original
  }

  /** `ClipboardItem` is a class, which JavaScript sees as a function */
  private def clipboardItem(): js.Dynamic = {
    val item: js.Function0[Unit] = () => ()
    item.asInstanceOf[js.Dynamic]
  }

  "Clipboard" - {
    "is supported if the browser can hold its type of content" in {
      val item = clipboardItem()
      item.supports = (contentType: String) => contentType == "web application/test-encoded"
      withClipboardItem(item)(clipboard.isSupported shouldBe true)

      val other = clipboardItem()
      other.supports = (contentType: String) => contentType == "text/plain"
      withClipboardItem(other)(clipboard.isSupported shouldBe false)
    }

    "isn't supported if the browser" - {
      "doesn't have ClipboardItem" in withClipboardItem(js.undefined)(clipboard.isSupported shouldBe false)
      "can't say what ClipboardItem supports" in withClipboardItem(clipboardItem())(clipboard.isSupported shouldBe false)
    }
  }
}
