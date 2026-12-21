package com.leagueplans.ui.dom.planning.map

import com.leagueplans.uicommon.facades.leaflet.{LayerGroup, LeafletMap, Marker}
import com.raquo.laminar.api.L
import com.raquo.laminar.nodes.DetachedRoot
import org.scalajs.dom

import scala.collection.mutable

private[map] object DrawnMarkers {
  /** A marker, and its content, mounted so that the tooltips in it work */
  final case class Drawn(marker: Marker, root: DetachedRoot[L.Div])
}

/** Markers on a layer of their own, by key, kept while they stay in view. There can be hundreds in
  * view, and panning moves few of them in or out, so only those are drawn or removed.
  */
private[map] final class DrawnMarkers[K](map: LeafletMap) {
  import DrawnMarkers.Drawn

  private val layer = new LayerGroup().addTo(map)
  private val drawn = mutable.Map.empty[K, Drawn]

  /** Draws the markers for the keys, keeping those already drawn and removing the rest */
  def show(keys: Set[K])(draw: K => Drawn): Unit = {
    drawn.filterInPlace { (key, marker) =>
      val keep = keys.contains(key)
      if (!keep) remove(marker)
      keep
    }
    (keys -- drawn.keySet).foreach { key =>
      val marker = draw(key)
      marker.marker.addTo(layer)
      drawn(key) = marker
    }
  }

  def isDrawn(key: K): Boolean =
    drawn.contains(key)

  /** Each marker drawn, by its key, and the element of its content */
  def foreach(f: (K, dom.HTMLElement) => Unit): Unit =
    drawn.foreach((key, marker) => f(key, marker.root.ref))

  def clear(): Unit = {
    drawn.values.foreach(remove)
    drawn.clear()
  }

  private def remove(marker: Drawn): Unit = {
    layer.removeLayer(marker.marker)
    marker.root.deactivate()
  }
}
