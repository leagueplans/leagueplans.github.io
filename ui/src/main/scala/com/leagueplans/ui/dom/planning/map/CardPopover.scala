package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.MapCoords.centre
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.uicommon.facades.leaflet.{DomEvent, LeafletMap}
import com.raquo.laminar.api.{L, eventPropToProcessor}
import com.raquo.laminar.nodes.RootNode
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object CardPopover {
  /** How far a card sits from its marker, in pixels */
  private val gap = 24
  /** How close a card may come to the map's edges, in pixels */
  private val edge = 4
  /** How long a card stays after the pointer leaves it and its marker, in milliseconds */
  private val linger = 120

  @js.native @JSImport("/styles/planning/map/cardPopover.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val popover: String = js.native
  }
}

/** A card beside a marker, opened while the pointer is on the marker. It stays while the pointer
  * is on the card, so that what's in it can be clicked, and closes a moment after the pointer
  * leaves both, unless it's pinned, when it stays until it's closed. It's plain DOM inside the
  * map's element rather than a Leaflet popup.
  *
  * @param onOpen told the key of each card as it opens
  * @param onClose told when a card closes
  * @param onUse told the key of the open card when something in it is clicked
  */
final class CardPopover(
  host: dom.HTMLElement,
  map: LeafletMap,
  onOpen: Int => Unit,
  onClose: () => Unit,
  onUse: Int => Unit
) {
  import CardPopover.*

  private var card = Option.empty[(Int, RootNode, dom.HTMLElement)]
  /** Where the open card is beside */
  private var anchor = Option.empty[WorldPoint]
  /** Keeps the open card where it fits when its content changes size, such as when it shows more */
  private val resizes = new dom.ResizeObserver((_, _) =>
    for ((_, _, element) <- card; at <- anchor) place(element, at)
  )
  private var closing = Option.empty[Int]
  private var pinned = false

  def isPinned: Boolean = pinned

  /** The key of the open card */
  def openKey: Option[Int] = card.map(_._1)

  /** Opens the card for the key beside the point, unless it's open already
    *
    * @param key what the card is for, such as a place's index in the scene
    * @param pin whether the card stays until it's closed, rather than until the pointer leaves
    */
  def open(key: Int, at: WorldPoint, pin: Boolean)(content: => L.Element): Unit = {
    cancelClose()
    if (card.exists(_._1 == key)) pinned ||= pin
    else {
      close()
      onOpen(key)
      val element = L.div(
        L.cls(Styles.popover),
        L.onMouseEnter --> (_ => cancelClose()),
        L.onMouseLeave --> (_ => scheduleClose()),
        // Leaflet looks for the card above a click's target to know it isn't the map's. A button
        // that replaces itself, such as one showing more visits, has left the card by then.
        L.onClick --> (_.stopPropagation()),
        // Before what was clicked acts, which may redraw the map, closing a card that isn't pinned
        L.onClick.useCapture --> (_ => onUse(key)),
        content
      )
      DomEvent.disableClickPropagation(element.ref)
      DomEvent.disableScrollPropagation(element.ref)
      val root = L.render(host, element)
      place(element.ref, at)
      card = Some((key, root, element.ref))
      anchor = Some(at)
      resizes.observe(element.ref)
      pinned = pin
    }
  }

  /** Moves the open card beside the point, such as when the map has moved under it */
  def follow(at: WorldPoint): Unit = {
    anchor = Some(at)
    card.foreach((_, _, element) => place(element, at))
  }

  /** Closes a card soon, unless it's pinned */
  def scheduleClose(): Unit =
    if (!pinned) {
      cancelClose()
      closing = Some(dom.window.setTimeout(() => close(), linger))
    }

  /** Closes the card unless it's pinned */
  def closeUnpinned(): Unit =
    if (!pinned) close()

  def close(): Unit = {
    cancelClose()
    card.foreach { (_, root, element) =>
      resizes.unobserve(element)
      root.unmount()
      onClose()
    }
    card = None
    anchor = None
    pinned = false
  }

  private def cancelClose(): Unit = {
    closing.foreach(dom.window.clearTimeout)
    closing = None
  }

  /** Beside the point, on whichever side has the room */
  private def place(element: dom.HTMLElement, at: WorldPoint): Unit = {
    val point = map.latLngToContainerPoint(centre(at))
    val size = map.getSize()
    val (width, height) = (element.offsetWidth, element.offsetHeight)
    val left =
      if (point.x + gap + width <= size.x - edge) point.x + gap
      else Math.max(edge, point.x - gap - width)
    val top = Math.max(edge, Math.min(point.y - 14, size.y - height - edge))
    element.style.left = s"${left}px"
    element.style.top = s"${top}px"
  }
}
