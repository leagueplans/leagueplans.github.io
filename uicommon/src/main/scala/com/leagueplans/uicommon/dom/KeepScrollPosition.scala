package com.leagueplans.uicommon.dom

import com.raquo.laminar.api.{L, eventPropToProcessor, seqToModifier}
import org.scalajs.dom

import scala.collection.mutable

object KeepScrollPosition {
  /** Remembers how far an element, and everything inside it, has been scrolled, and scrolls them back
    * when the element returns to the page. Browsers forget it as soon as an element is taken out. */
  def apply(): L.Modifier[L.HtmlElement] = {
    val positions = mutable.Map.empty[dom.Element, (Double, Double)]

    List(
      // Scroll events don't bubble, so the ones from inside can only be seen on their way down
      L.onScroll.useCapture --> (_.target match {
        case scrolled: dom.Element => positions += scrolled -> (scrolled.scrollLeft, scrolled.scrollTop)
        case _ => ()
      }),
      L.onMountCallback { context =>
        // Not the ones that have been replaced since, which would never be let go
        positions.filterInPlace((scrolled, _) => context.thisNode.ref.contains(scrolled))
        // The page around the element can still be changing size, which would move what's in view.
        // It has settled by the next frame, and nothing is drawn before then.
        dom.window.requestAnimationFrame(_ =>
          positions.foreach { case (scrolled, (left, top)) =>
            scrolled.scrollLeft = left
            scrolled.scrollTop = top
          }
        ): Unit
      }
    )
  }
}
