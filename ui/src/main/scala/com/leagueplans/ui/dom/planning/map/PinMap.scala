package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileKey
import com.leagueplans.ui.dom.planning.map.MapCoords.centre
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.uicommon.facades.leaflet.{CRS, LeafletMap, LeafletStyles, MapOptions, ViewOptions}
import com.raquo.laminar.api.L
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A small map of where a point is, with a pin on it, on the game's map that shows it. It can't
  * be moved or zoomed: the Map section is for that. Its tiles load only while it's on the page.
  */
object PinMap {
  def apply(point: WorldPoint): L.Div =
    L.div(
      L.cls(Styles.pinMap),
      L.onMountUnmountCallbackWithState(
        mount = context => {
          // Referenced so that the stylesheet is bundled
          val _ = LeafletStyles
          val map = new LeafletMap(context.thisNode.ref, new MapOptions {
            crs = CRS.Simple
            minZoom = TileKey.minZoom
            maxZoom = PlaneTiles.maxZoom
            zoomControl = false
            attributionControl = false
            dragging = false
            scrollWheelZoom = false
            doubleClickZoom = false
            boxZoom = false
            touchZoom = false
            keyboard = false
          })
          val floors = Floors(map)
          var removed = false
          def show(atlas: Atlas): Unit =
            if (!removed) {
              val (view, shown) = atlas.project(point)
              map.setView(centre(shown), TileKey.nativeZoom.toDouble, new ViewOptions { animate = false })
              floors.show(PlaneTiles.base(view, atlas), shown.plane)
            }
          show(Atlas.loaded)
          // Until the game's maps load, the point is shown in the world's own layout
          if (!Atlas.load.isCompleted) Atlas.load.foreach(show)
          // Leaflet measures its element only when asked. Asked again when the details are resized,
          // it keeps the point in the middle, under the pin.
          val observer = new dom.ResizeObserver((_, _) => map.invalidateSize(): Unit)
          observer.observe(context.thisNode.ref)
          () => { removed = true; observer.disconnect(); map.remove(): Unit }
        },
        unmount = (_, remove) => remove.foreach(_())
      ),
      L.div(L.cls(Styles.pin))
    )

  @js.native @JSImport("/styles/planning/map/pinMap.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val pinMap: String = js.native
    val pin: String = js.native
  }
}
