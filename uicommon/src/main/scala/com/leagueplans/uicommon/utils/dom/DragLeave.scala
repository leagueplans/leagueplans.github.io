package com.leagueplans.uicommon.utils.dom

import org.scalajs.dom.{DragEvent, Element, Node}

object DragLeave {
  /** Whether a dragleave is only moving between the element's own descendants. Browsers don't
    * always say where the pointer went, so without that it goes by where the pointer is.
    */
  def isWithin(event: DragEvent, element: Element): Boolean =
    event.relatedTarget match {
      case node: Node => element.contains(node)
      case _ =>
        val bounds = element.getBoundingClientRect()
        event.clientX > bounds.left && event.clientX < bounds.right &&
          event.clientY > bounds.top && event.clientY < bounds.bottom
    }
}
