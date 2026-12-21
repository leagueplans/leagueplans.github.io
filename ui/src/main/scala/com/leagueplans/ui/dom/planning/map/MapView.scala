package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileKey
import com.leagueplans.ui.dom.planning.map.Camera.{Area, Move}
import com.leagueplans.ui.dom.planning.map.MapCoords.{area, bounds, centre, latLng}
import com.leagueplans.ui.dom.planning.map.MapScene.{Focus, Phase, Place, PlanOrder, Scene}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.facades.leaflet.*
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object MapView {
  /** How close together, in pixels, steps must be to share a marker */
  private val radius = 26

  /** Whether a click places the focused step rather than picking a step. Cmd on a Mac, where
    * Ctrl+click opens the context menu. */
  def isPlacing(event: dom.ModifierKeyEvent): Boolean =
    (event.ctrlKey || event.metaKey) && !event.altKey

  /** Where the map opens, at the native zoom: Lumbridge */
  private val start = WorldPoint(3222, 3218, plane = 0)

  /** The furthest out that the markers' badges are drawn. Further out they'd be clutter, and draw
    * the eye from the plan's places. */
  private val detailFromZoom = 0

  /** How much room is left around the plan's steps when they're fitted to, in pixels, since their
    * markers spread around their points */
  private val stepsPadding = 40

  @js.native @JSImport("/styles/planning/map/mapView.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val map: String = js.native
  }
}

/** A map of where the plan's steps happen, drawn with Leaflet in the given element, which follows
  * the focused step, and opens on the whole plan when nothing is focused. It picks out the markers
  * of the step under the pointer in the plan, and says which steps are at the marker under the
  * pointer. It puts together the [[Floors]], [[RouteLines]], [[PlaceMarkers]] and a
  * [[PlaceCard]] in a [[CardPopover]], from the [[MapScene]].
  *
  * The map is drawn from scratch whenever it's told about a change or the view moves, which is
  * fast enough for the largest plans known. It's only told about changes while it's on show, so it
  * does nothing while hidden, and catches up when told again.
  *
  * @param onFocus told the step to focus, when one is picked from the map
  * @param onPlace told where to put the focused step, on a Ctrl+click. On a marker, that's the
  *                marker's own tile, so that steps at the same spot share it exactly.
  * @param onShown told the game's maps, and the map and floor on show, whenever they change
  * @param onHover told the steps at the marker under the pointer, and nothing once it's left
  */
final class MapView(
  host: dom.HTMLElement,
  onFocus: Step.ID => Unit,
  onPlace: WorldPoint => Unit,
  onShown: (Atlas, Int, Int) => Unit,
  onHover: Set[Step.ID] => Unit,
  tooltip: Tooltip
) {
  import MapView.*

  // Referenced so that the stylesheet is bundled
  private val _ = LeafletStyles
  host.classList.add(Styles.map)

  private val map =
    new LeafletMap(host, new MapOptions {
      crs = CRS.Simple
      minZoom = TileKey.minZoom
      maxZoom = PlaneTiles.maxZoom
      zoomControl = false
      // [[resized]] covers it, and the window would keep the map in memory once its plan is closed
      trackResize = false
    })

  private var forest = Option.empty[Forest[Step.ID, Step]]
  private var plan = PlanOrder(Vector.empty, Map.empty)
  private var focusID = Option.empty[Step.ID]
  private var focus = Option.empty[Focus]
  private var settings = MapSettings.default
  private val atlas = Atlas.empty
  /** The map on show */
  private var view = Atlas.elsewhere
  private var plane = 0
  private var scene = Scene.empty
  private var started = false
  /** Whether the map is on the page. Nothing is drawn while it isn't. */
  private var onPage = false
  /** The step under the pointer in the plan, whose markers are picked out */
  private var highlighted = Option.empty[Step.ID]
  /** The place whose marker the pointer is over, if it has told [[onHover]] so */
  private var hovered = Option.empty[Int]
  /** The steps of the pinned card, and where it pointed */
  private var pin = Option.empty[(Set[Step.ID], WorldPoint)]
  /** The scene and place the pinned card was last drawn for */
  private var pinShown = Option.empty[(Scene, Int)]

  private val floors = Floors(map)
  // Made first, so that the lines go under the markers
  private val lines = RouteLines(map)
  private val markers = PlaceMarkers(map, new PlaceMarkers.Handler {
    def entered(place: Place, index: Int): Unit = {
      // A pinned card stays until it's closed, so hovering elsewhere leaves it be
      if (!popover.isPinned) popover.open(index, place.anchor, pin = false)(card(place))
      hovered = Some(index)
      onHover(place.members.map(plan.located(_).step).toSet)
    }
    def left(): Unit = {
      popover.scheduleClose()
      unhover()
    }
    def clicked(place: Place, event: LeafletMouseEvent): Unit =
      // The anchor is the place's first step's tile
      if (isPlacing(event.originalEvent)) onPlace(plan.located(place.members.head).world)
      else {
        pinCard(place)
        if (place.members.size == 1) onFocus(plan.located(place.members.head).step)
      }
    def followed(view: Int, point: WorldPoint): Unit =
      showOn(view, point, map.getZoom().toInt)
    def floorChosen(plane: Int): Unit =
      showPlane(plane)
  }, tooltip)
  private val popover = CardPopover(
    host,
    map,
    onOpen = lines.reveal,
    onClose = () => lines.hideRevealed(),
    // Something in the card is in use, so it shouldn't go when the pointer strays off it
    onUse = index => scene.places.lift(index).foreach(pinCard)
  )

  /** Opens the place's card to stay, or keeps the open one, until it's closed */
  private def pinCard(place: Place): Unit = {
    val index = scene.places.indexOf(place)
    if (popover.openKey.exists(_ != index)) popover.close()
    pin = Some((place.members.map(plan.located(_).step).toSet, place.anchor))
    pinShown = Some((scene, index))
    popover.open(index, place.anchor, pin = true)(card(place))
  }

  map.setView(centre(start), TileKey.nativeZoom, new ViewOptions { animate = false })
  floors.show(PlaneTiles.base(view, atlas), plane)

  map.on[LeafletEvent]("zoomend", _ => { rebuildScene(); render() })
  map.on[LeafletEvent]("moveend", _ => render())
  // Markers keep their clicks to themselves, so this is a click on the map itself
  map.on[LeafletMouseEvent]("click", event =>
    if (isPlacing(event.originalEvent))
      atlas.unproject(view, WorldPoint(Math.floor(event.latlng.lng).toInt, Math.floor(event.latlng.lat).toInt, plane))
        .foreach(onPlace)
    else
      unpin()
  )

  /** Catches up with a change to the size of the map's element */
  def resized(): Unit =
    map.invalidateSize(): Unit

  /** Takes down the markers and cards until the next [[update]]. The tooltips on markers keep hold of
    * them, and so of the map, which would stay in memory if its plan were closed while it's hidden. */
  def hidden(): Unit = {
    onPage = false
    unpin()
    unhover()
    markers.clear()
  }

  /** Closes the pinned card, if there is one, as Escape does */
  def unpin(): Unit = {
    pin = None
    pinShown = None
    popover.close()
  }

  def update(newForest: Forest[Step.ID, Step], newFocusID: Option[Step.ID], newSettings: MapSettings): Unit = {
    // The element may have changed size while the section was hidden
    resized()
    val planChanged = !forest.exists(_ eq newForest)
    if (planChanged) {
      forest = Some(newForest)
      plan = PlanOrder(newForest, atlas)
    }
    val focusChanged = !started || newFocusID != focusID
    focusID = newFocusID
    val newFocus = newFocusID.flatMap(Focus(newForest, plan, _))
    if (!started || planChanged || newFocus != focus || newSettings != settings) {
      focus = newFocus
      settings = newSettings
      rebuildScene()
    }
    // Moving the map draws it by itself, but only if it actually moves
    if (!started && focusID.isEmpty) overview(): Unit
    else if (focusChanged) follow()
    started = true
    onPage = true
    render()
  }

  /** Picks out the markers of the step, and of its substeps */
  def highlight(step: Option[Step.ID]): Unit =
    if (step != highlighted) {
      highlighted = step
      markers.highlight(highlightedPlaces)
    }

  private def highlightedPlaces: Set[Int] =
    (for {
      step <- highlighted
      forest <- forest
      range <- Focus(forest, plan, step)
    } yield scene.places.indices.filter(index =>
      scene.places(index).members.exists(member => range.phaseOf(plan.located(member).position) == Phase.Focus)
    ).toSet).getOrElse(Set.empty)

  private def unhover(): Unit =
    if (hovered.nonEmpty) {
      hovered = None
      onHover(Set.empty)
    }

  def showPlane(newPlane: Int): Unit =
    switchTo(view, newPlane)

  /** Shows the map and floor, without moving */
  private def switchTo(newView: Int, newPlane: Int): Unit =
    if (newView != view || newPlane != plane) {
      view = newView
      plane = newPlane
      floors.show(PlaneTiles.base(view, atlas), plane)
      onShown(atlas, view, plane)
      render()
    }

  /** Centres the map on a point as the map shows it, on its floor, zoomed in at least as far as the
    * zoom */
  private def showOn(newView: Int, point: WorldPoint, zoom: Int): Unit = {
    switchTo(newView, point.plane)
    map.setView(centre(point), Math.max(map.getZoom(), zoom.toDouble), new ViewOptions { animate = false })
  }

  private def pxPerTile: Double =
    Math.pow(2, map.getZoom())

  private def rebuildScene(): Unit =
    scene = MapScene(plan, focus, pxPerTile, radius, settings.behind, settings.ahead)

  /** Takes in the whole plan, as far as [[MapScene.overview]] goes.
    *
    * @return whether there was anything to take in
    */
  private def overview(): Boolean = {
    val located = MapScene.overview(plan)
    val size = map.getSize()
    val shown = located.nonEmpty && size.x > 0 && size.y > 0
    if (shown) {
      switchTo(located.head.view, located.head.point.plane)
      map.fitBounds(bounds(Area.around(located.map(_.point))), new FitBoundsOptions {
        animate = false
        padding = js.Tuple2(stepsPadding, stepsPadding)
        maxZoom = TileKey.nativeZoom.toDouble
      })
    }
    shown
  }

  /** Brings the focused step, or the route through its substeps, into view */
  private def follow(): Unit =
    for {
      focus <- focus
      located = MapScene.framing(plan, focus)
      primary <- located.headOption
      size = map.getSize() if size.x > 0 && size.y > 0
    } {
      val points = located.map(_.point)
      switchTo(primary.view, primary.point.plane)
      Camera.follow(points, area(map.getBounds()), pxPerTile, Camera.Size(size.x, size.y)) match {
        case Move.Stay => ()
        case Move.Pan(x, y) => map.setView(latLng(x, y), map.getZoom(), new ViewOptions { animate = false })
        case Move.Fit(route) =>
          map.fitBounds(bounds(route), new FitBoundsOptions { animate = false; padding = js.Tuple2(stepsPadding, stepsPadding) })
      }
    }

  private def render(): Unit = if (onPage) {
    lines.clear()
    val visible = area(map.getBounds().pad(0.15))

    val shown = scene.places.indices.iterator.filter { index =>
      val place = scene.places(index)
      place.side.view == view && visible.contains(place.anchor.x, place.anchor.y)
    }
    markers.show(scene, plane, badgesShown = map.getZoom() >= detailFromZoom, shown, index => PlaceMarkers.Marks(
      first = scene.first.contains(index),
      since = scene.since.contains(index),
      next = scene.next.contains(index),
      upcoming = scene.upcoming(index),
      badge = scene.badges.get(index)
    ))
    // A marker that goes doesn't say that the pointer left it
    if (hovered.exists(!markers.isDrawn(_))) {
      popover.closeUnpinned()
      unhover()
    }
    markers.highlight(highlightedPlaces)
    lines.draw(scene, view, settings.longHop, pxPerTile, visible)
    showPinned()
  }

  /** Keeps a pinned card on its steps' marker, whichever that is now: zooming merges and splits
    * markers, and a change to the plan can move or remove the steps */
  private def showPinned(): Unit =
    pin.foreach { (steps, at) =>
      val members = plan.located.indices.filter(index => steps.contains(plan.located(index).step)).toSet
      PlaceVisits.pinnedPlace(scene.places, members, at) match {
        case Some(index) if scene.places(index).side.view != view => unpin()
        case None => unpin()
        case Some(index) =>
          val place = scene.places(index)
          if (pinShown.exists((shownScene, shownIndex) => (shownScene eq scene) && shownIndex == index)) {
            popover.follow(place.anchor)
            lines.reveal(index)
          } else {
            popover.close()
            pinShown = Some((scene, index))
            popover.open(index, place.anchor, pin = true)(card(place))
          }
      }
    }

  private def card(place: Place) =
    PlaceCard(place, plan, focus, pathOf, atlas.name, onFocus, tooltip)

  /** The descriptions of the steps that hold all the located steps, top level first */
  private def pathOf(members: Vector[Int]): List[String] =
    forest.toList.flatMap(forest =>
      PlaceVisits.commonPrefix(members.map(index => forest.ancestors(plan.located(index).step).reverse))
        .flatMap(forest.nodes.get)
        .map(_.description)
    )
}
