package com.leagueplans.uicommon.dom

import com.raquo.airstream.core.Observer
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor}
import org.scalajs.dom.{Element, KeyValue}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A handle on the left edge of a column, which resizes the column when dragged, or with the left
  * and right arrow keys. The column must be positioned (e.g. `position: relative`), since the handle
  * is placed against its edge. Moving it left widens the column.
  */
object Splitter {
  /** How far each press of an arrow key moves the handle, in pixels */
  private val keyStep = 20

  /** @param currentWidth the column's width when a drag starts
    * @param onResize the width a drag asks for, before any limits are applied
    * @param onRelease told when a drag ends, or after each press of a key
    */
  def apply(
    currentWidth: () => Int,
    onResize: Observer[Int],
    onRelease: Observer[Unit]
  ): L.Div = {
    val drag = Var(Option.empty[(startX: Double, startWidth: Int)])
    // For screen readers, which say it as the handle is reached and moved
    val announcedWidth = Var(currentWidth())

    L.div(
      L.cls(Styles.splitter),
      L.cls(Styles.dragging) <-- drag.signal.map(_.isDefined),
      L.role("separator"),
      L.aria.orientation("vertical"),
      L.aria.label("Column width"),
      L.aria.valueNow <-- announcedWidth.signal.map(_.toDouble),
      L.aria.valueText <-- announcedWidth.signal.map(width => s"$width pixels"),
      L.tabIndex(0),
      L.onFocus --> (_ => announcedWidth.set(currentWidth())),
      L.onKeyDown.filter(event => !event.ctrlKey && !event.metaKey && !event.altKey && !event.shiftKey) --> { event =>
        val change = event.key match {
          case KeyValue.ArrowLeft => Some(keyStep)
          case KeyValue.ArrowRight => Some(-keyStep)
          case _ => None
        }
        change.foreach { change =>
          event.preventDefault()
          onResize.onNext(currentWidth() + change)
          announcedWidth.set(currentWidth())
          onRelease.onNext(())
        }
      },
      L.onPointerDown.filter(_.button == 0) --> { event =>
        event.preventDefault()
        event.target.asInstanceOf[Element].setPointerCapture(event.pointerId)
        drag.set(Some((event.clientX, currentWidth())))
      },
      L.onPointerMove.compose(_.withCurrentValueOf(drag.signal)) --> {
        case (event, Some((startX, startWidth))) =>
          onResize.onNext(startWidth + (startX - event.clientX).round.toInt)
        case (_, None) =>
          ()
      },
      L.onPointerUp.mapToUnit --> (_ => release(drag, onRelease)),
      L.onPointerCancel.mapToUnit --> (_ => release(drag, onRelease))
    )
  }

  private def release(
    drag: Var[Option[(startX: Double, startWidth: Int)]],
    onRelease: Observer[Unit]
  ): Unit =
    if (drag.now().nonEmpty) {
      drag.set(None)
      onRelease.onNext(())
    }

  @js.native @JSImport("/styles/common/splitter.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val splitter: String = js.native
    val dragging: String = js.native
  }
}
