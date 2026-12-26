package com.leagueplans.uicommon.utils.dom

import org.scalajs.dom.Element

import scala.scalajs.js

object ElementOps {
  extension (self: Element) {
    /** Scrolls only as far as it takes to show the element, and not at all if it's already in view.
      * scala-js-dom's `scrollIntoView` can't ask for this, as its options lack `block`. */
    def scrollToNearest(): Unit = {
      self.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = "nearest"))
      ()
    }
  }
}
