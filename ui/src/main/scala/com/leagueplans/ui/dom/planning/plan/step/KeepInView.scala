package com.leagueplans.ui.dom.planning.plan.step

import org.scalajs.dom.{Element, Event, EventTarget, HTMLElement, HTMLTextAreaElement, KeyValue, KeyboardEvent, document, window}

import scala.annotation.tailrec
import scala.concurrent.duration.{DurationDouble, DurationInt, FiniteDuration}
import scala.scalajs.js

/** Scrolls to a step that has just taken the focus, and keeps it in view until the plan has settled.
  *
  * One scroll isn't enough in a big plan. Steps have almost no height until they're drawn, which
  * happens as they come into view, so the steps around this one grow after the scroll, and push it
  * away. The headers of the steps that it's inside stick to the top of the plan, and can cover it too.
  */
object KeepInView {
  /** How long the step has to stay in view before the plan counts as settled. Longer than a superstep
    * takes to open. */
  private[step] val settledAfter = 300.millis
  private[step] val giveUpAfter = 1500.millis

  /** How far inside the header's edges to look, in pixels. Heights aren't whole numbers of pixels, so
    * the next step can cover the last pixel or two of one that's in full view. */
  private val edge = 5

  private val pointerEvents = List("wheel", "touchmove", "pointerdown")
  private val scrollKeys = Set(
    KeyValue.PageUp, KeyValue.PageDown, KeyValue.Home, KeyValue.End, KeyValue.ArrowUp, KeyValue.ArrowDown, " "
  )

  /** Stops early if the step loses the focus, or the player scrolls, as they've then moved on.
    * @param header the part of the step to show, as the step holds its substeps too */
  def apply(step: HTMLElement, header: HTMLElement): Unit =
    apply(step, header, focused = step)

  /** For a row that holds a text box, whose typing doesn't count as scrolling
    * @param box what has the focus, rather than the row itself */
  def aroundBox(row: HTMLElement, box: HTMLTextAreaElement): Unit =
    scrollParentOf(row).foreach(plan =>
      // There may not be room for a tall one, and the browser follows the typing by itself
      if (isTall(row, plan)) scrollIntoView(row, block = "nearest") else apply(row, row, focused = box)
    )

  private def apply(step: HTMLElement, header: HTMLElement, focused: HTMLElement): Unit =
    scrollParentOf(step).foreach { plan =>
      var playerHasScrolled = false
      val onPointer: js.Function1[Event, Unit] = _ => playerHasScrolled = true
      val onKey: js.Function1[KeyboardEvent, Unit] = event =>
        if (scrollKeys.contains(event.key) && !event.ctrlKey && !event.metaKey && !isTypedInto(event.target))
          playerHasScrolled = true

      pointerEvents.foreach(window.addEventListener(_, onPointer, useCapture = true))
      window.addEventListener("keydown", onKey, useCapture = true)

      def stop(): Unit = {
        pointerEvents.foreach(window.removeEventListener(_, onPointer, useCapture = true))
        window.removeEventListener("keydown", onKey, useCapture = true)
      }

      def check(progress: Progress): Unit =
        if (playerHasScrolled || document.activeElement != focused) stop()
        else {
          // Its start is enough if there may not be room for all of it
          val startOnly = isTall(header, plan)
          val inView = isInView(header, plan, startOnly)
          if (!inView) {
            if (startOnly) scrollToStart(step, header) else scrollIntoView(header, block = "center")
          }
          window.requestAnimationFrame { now =>
            progress.next(inView, now.millis) match {
              case Some(next) => check(next)
              case None => stop()
            }
          }: Unit
        }

      check(Progress(startedAt = window.performance.now().millis, inViewSince = None))
    }

  /** @param inViewSince when the step was first seen to be in view, if it has been ever since */
  private[step] final case class Progress(startedAt: FiniteDuration, inViewSince: Option[FiniteDuration]) {
    /** What to carry on with, or None if it's time to stop */
    def next(inView: Boolean, now: FiniteDuration): Option[Progress] = {
      val since = Option.when(inView)(inViewSince.getOrElse(now))
      val hasSettled = since.exists(now - _ >= settledAfter)
      Option.when(!hasSettled && now - startedAt < giveUpAfter)(copy(inViewSince = since))
    }
  }

  private def isTall(header: HTMLElement, plan: Element): Boolean =
    header.clientHeight > plan.clientHeight / 2

  private def isTypedInto(target: EventTarget): Boolean =
    target match {
      case _: HTMLTextAreaElement => true
      case _ => false
    }

  private def isInView(header: HTMLElement, plan: Element, startOnly: Boolean): Boolean = {
    val area = header.getBoundingClientRect()
    val room = plan.getBoundingClientRect()
    val middle = (area.left + area.right) / 2
    val top = area.top + edge
    val heights = if (startOnly) List(top) else List(top, area.bottom - edge)

    heights.forall(y =>
      y >= room.top && y <= room.bottom && !isCovered(header, plan, document.elementFromPoint(middle, y))
    )
  }

  /** Something over the whole plan, such as a dialog or a message, doesn't count, as scrolling won't help */
  private def isCovered(header: HTMLElement, plan: Element, onTop: Element): Boolean =
    onTop != null && plan.contains(onTop) && !header.contains(onTop)

  /** Scrolls to the step rather than its header, which moves as the plan scrolls while it's stuck to the
    * top, and leaves room for the headers above it */
  private def scrollToStart(step: HTMLElement, header: HTMLElement): Unit = {
    step.style.setProperty("scroll-margin-top", header.style.top)
    scrollIntoView(step, block = "start")
  }

  // scala-js-dom's ScrollIntoViewOptions lacks `block`
  private def scrollIntoView(element: HTMLElement, block: String): Unit = {
    element.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = block))
    ()
  }

  @tailrec
  private def scrollParentOf(element: Element): Option[Element] =
    element.parentNode match {
      case parent: HTMLElement =>
        if (Set("auto", "scroll").contains(window.getComputedStyle(parent).overflowY)) Some(parent)
        else scrollParentOf(parent)
      case _ => None
    }
}
