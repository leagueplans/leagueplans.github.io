package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.{GameMap, TileKey}
import com.leagueplans.ui.dom.planning.map.Camera.{Area, Move}
import com.leagueplans.ui.dom.planning.map.MapCoords.{area, bounds, centre, latLng}
import com.leagueplans.ui.dom.planning.map.MapScene.{Focus, Phase, Place, PlanOrder, Scene}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.facades.leaflet.*
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.L
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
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

  /** The furthest out that the entrances to other maps, and the markers' badges, are drawn.
    * Further out they'd be clutter, and draw the eye from the plan's places. */
  private val detailFromZoom = 0

  /** How much room is left around one of the game's maps when it's fitted to, in pixels */
  private val fitPadding = 20

  /** How much room is left around the plan's steps when they're fitted to, in pixels: more than
    * around a map, since their markers spread around their points */
  private val stepsPadding = 40

  /** How soon before a zoom's animation a move counts as just before it, in milliseconds: a few frames */
  private val justBefore = 60

  @js.native @JSImport("/styles/planning/map/mapView.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val map: String = js.native
    val outlined: String = js.native
    val link: String = js.native
  }
}

/** A map of where the plan's steps happen, drawn with Leaflet in the given element, which follows
  * the focused step, and opens on the whole plan when nothing is focused. It picks out the markers
  * of the step under the pointer in the plan, and says which steps are at the marker under the
  * pointer. It puts together the [[Floors]], [[RouteLines]], [[PlaceMarkers]] and a
  * [[PlaceCard]] in a [[CardPopover]], from the [[MapScene]].
  *
  * It shows one of the game's maps at a time, as the [[Atlas]] has them, and follows the focus from
  * one to another. The plan's points are stored as they are in the game world, and drawn where
  * their map shows them. Until the game's maps load, or if they can't, everything is shown in the
  * world's own layout.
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
  // Leaflet lets it take the focus, for its keys
  host.setAttribute("role", "region")
  host.setAttribute("aria-label", "Map. The arrow keys move it, and plus and minus zoom.")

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
  /** Whether the plan's steps are drawn, or hidden to see and click the map under them */
  private var stepsShown = true
  private var atlas = Atlas.empty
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
  /** Where the pointer last was, in pixels from the map's top left */
  private var pointer = (0.0, 0.0)
  /** The steps that the last card to open without being pinned is for */
  private var previewed = Set.empty[Step.ID]
  /** The steps of the pinned card, and where it pointed */
  private var pin = Option.empty[(Set[Step.ID], WorldPoint)]
  /** The scene and place the pinned card was last drawn for */
  private var pinShown = Option.empty[(Scene, Int)]

  /** Whether the map is partway through an animated zoom, which only the player starts */
  private var zooming = false
  /** The last move asked for during that zoom, or just before it */
  private var waiting = Option.empty[() => Unit]
  /** The last move made, and when */
  private var lastMove = Option.empty[(() => Unit, Double)]

  /** Whether the player has moved the map since it last moved by itself */
  private var movedByPlayer = false
  /** Counts what changes the map on show, so that an answer that comes late can tell it's out of date */
  private var moves = 0

  private val floors = Floors(map)
  // Made first, so that the lines and entrances go under the markers
  private val lines = RouteLines(map)
  /** The entrances drawn, which don't change with the plan */
  private val links = DrawnMarkers[GameMap.Link](map)
  private val markers = PlaceMarkers(map, new PlaceMarkers.Handler {
    def entered(place: Place, index: Int): Unit = {
      // A pinned card stays until it's closed, so hovering elsewhere leaves it be
      val steps = stepsAt(place)
      if (!popover.isPinned) {
        popover.open(index, place.anchor, pin = false)(card(place))
        previewed = steps
      }
      hovered = Some(index)
      onHover(steps)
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
      showOn(view, point, openingZoom(view))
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
    pin = Some((stepsAt(place), place.anchor))
    pinShown = Some((scene, index))
    popover.open(index, place.anchor, pin = true)(card(place))
  }

  map.setView(centre(start), TileKey.nativeZoom, new ViewOptions { animate = false })
  floors.show(PlaneTiles.base(view, atlas), plane)

  /** Moves from the world's own layout to the game's maps, once they've loaded
    *
    * @param late whether they couldn't be loaded at first, in which case the map has been used
    *             without them, and stays where it is. It does so too if the player has moved it
    *             while they were loading.
    */
  def useMaps(loaded: Atlas, late: Boolean): Unit =
    if (loaded.hasMaps && !atlas.hasMaps) {
      val stay = late || movedByPlayer
      val here = map.getCenter()
      atlas = loaded
      val (newView, shown) =
        atlas.project(if (stay) WorldPoint(Math.floor(here.lng).toInt, Math.floor(here.lat).toInt, plane) else start)
      view = newView
      plane = shown.plane
      forest.foreach { forest =>
        plan = PlanOrder(forest, atlas)
        focus = focusID.flatMap(Focus(forest, plan, _))
      }
      // Where the focus is, the plan is, or else where the map was
      if (stay) showOn(newView, shown, map.getZoom().toInt)
      else if (focus.nonEmpty) follow()
      else if (!overview()) showOn(newView, shown, map.getZoom().toInt)
      rebuildScene()
      floors.show(PlaneTiles.base(view, atlas), plane)
      outline()
      onShown(atlas, view, plane)
      render()
    }

  /** Whether the tile index of the map on show couldn't be loaded */
  def indexFailed: Signal[Boolean] =
    floors.indexFailed

  /** Whether none of the pictures of the map on show could be loaded */
  def nothingLoaded: Signal[Boolean] =
    floors.nothingLoaded

  /** Asks again for the tile index of the map on show, or its pictures, if they couldn't be loaded
    *
    * @param force asks even if they have only just failed to load
    */
  def retry(force: Boolean): Future[Unit] =
    floors.retry(force)

  map.on[LeafletEvent]("zoomanim", _ => {
    zooming = true
    movedByPlayer = true
    // Where the zoom ends was settled a frame ago, so a move made since then is about to be undone
    waiting = lastMove.collect { case (change, at) if dom.window.performance.now() - at < justBefore => change }
  })
  map.on[LeafletEvent]("dragstart", _ => movedByPlayer = true)
  map.on[LeafletEvent]("zoomend", _ => {
    zooming = false
    rebuildScene()
    render()
    val move = waiting
    waiting = None
    move.foreach(_())
  })
  map.on[LeafletEvent]("moveend", _ => render())
  // Markers keep their clicks to themselves, so this is a click on the map itself
  map.on[LeafletMouseEvent]("click", event =>
    if (isPlacing(event.originalEvent))
      atlas.unproject(view, WorldPoint(Math.floor(event.latlng.lng).toInt, Math.floor(event.latlng.lat).toInt, plane))
        .foreach(onPlace)
    else
      unpin()
  )
  host.addEventListener("mousemove", (event: dom.MouseEvent) => {
    val at = host.getBoundingClientRect()
    pointer = (event.clientX - at.left, event.clientY - at.top)
  })
  // Once the markers have been drawn again: one doesn't say that it has moved from under the pointer
  map.on[LeafletEvent]("moveend", _ => {
    if (popover.openKey.exists(!isPointedAt(_))) popover.closeUnpinned()
    if (hovered.exists(!isPointedAt(_))) unhover()
  })

  /** Catches up with a change to the size of the map's element. The map keeps its centre, so narrowing
    * it can push the focused step's marker off the side. If so, it's brought back, unless the player
    * had already moved the map away from it. */
  def resized(): Unit = {
    val wasInView = focusIsInView()
    map.invalidateSize()
    if (wasInView && !focusIsInView()) follow()
  }

  private def focusIsInView(): Boolean =
    focus.flatMap(MapScene.framing(plan, _).headOption).exists(located =>
      located.view == view && map.getBounds().contains(latLng(located.point.x, located.point.y))
    )

  /** Takes down the markers and cards until the next [[update]]. The tooltips on markers keep hold of
    * them, and so of the map, which would stay in memory if its plan were closed while it's hidden. */
  def hidden(): Unit = {
    onPage = false
    unpin()
    unhover()
    markers.clear()
    links.clear()
  }

  /** Closes the pinned card, if there is one, as Escape does */
  def unpin(): Unit = {
    pin = None
    pinShown = None
    popover.close()
  }

  /** Draws the plan's steps on the map, or hides them */
  def showSteps(show: Boolean): Unit =
    if (show != stepsShown) {
      stepsShown = show
      if (started) render()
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

  private def stepsAt(place: Place): Set[Step.ID] =
    place.members.map(plan.located(_).step).toSet

  /** Whether the pointer is about where the place's marker is */
  private def isPointedAt(index: Int): Boolean =
    scene.places.lift(index).exists { place =>
      val at = map.latLngToContainerPoint(centre(place.anchor))
      Math.hypot(at.x - pointer._1, at.y - pointer._2) <= radius
    }

  private def unhover(): Unit =
    if (hovered.nonEmpty) {
      hovered = None
      onHover(Set.empty)
    }

  def showPlane(newPlane: Int): Unit = {
    movedByPlayer = true
    switchTo(view, newPlane)
  }

  /** Outlines what the game's maps other than the surface show, which can be dark and scattered
    * enough to be lost against the background. The surface fills its map, so it needs none. */
  private def outline(): Unit =
    host.classList.toggle(Styles.outlined, atlas.hasMaps && !atlas.isSurface(view)): Unit

  /** Shows the map and floor, without moving */
  private def switchTo(newView: Int, newPlane: Int): Unit =
    if (newView != view || newPlane != plane) {
      moves += 1
      if (newView != view) unpin()
      view = newView
      plane = newPlane
      floors.show(PlaneTiles.base(view, atlas), plane)
      outline()
      onShown(atlas, view, plane)
      render()
    }

  /** Shows another of the game's maps, where the game opens it. Elsewhere opens on the plan's
    * first step there, if it has one, or else on the whole of the largest area it shows, once
    * its tiles say where they are. */
  def showMap(newView: Int): Unit =
    if (newView != view)
      atlas.start(newView).orElse(plan.located.find(_.view == newView).map(_.point)) match {
        case Some(point) =>
          atlas.extent(newView).filter(area => fittingZoom(area) > map.getZoom()) match {
            // Whole, rather than as a speck at the old zoom
            case Some(area) =>
              fit(newView, point.plane, area)
            case None =>
              showOn(newView, point, map.getZoom().toInt)
          }
        case None =>
          moves += 1
          val asked = moves
          floors.tiles(PlaneTiles.base(newView, atlas)).foreach { available =>
            // Unless the map has moved to something else meanwhile
            if (moves == asked) {
              available.flatMap(tiles => TileAreas.largest(TileAreas.groundRegions(tiles))) match {
                case Some(area) =>
                  fit(newView, newPlane = 0, area)
                case None =>
                  showOn(newView, start, map.getZoom().toInt)
              }
            }
          }
      }

  /** How far in to see the whole of a map, or of part of one, though no further than the tiles'
    * own size */
  private def fittingZoom(area: Area): Int = {
    val size = map.getSize()
    Math.min(TileKey.nativeZoom, Camera.fittingZoom(area, Camera.Size(size.x, size.y), fitPadding))
  }

  /** Shows the whole of an area of a map */
  private def fit(newView: Int, newPlane: Int, area: Area): Unit =
    move { () =>
      switchTo(newView, newPlane)
      map.fitBounds(bounds(area), new FitBoundsOptions {
        animate = false
        padding = js.Tuple2(fitPadding, fitPadding)
        maxZoom = TileKey.nativeZoom.toDouble
      })
    }

  /** The zoom to open another map at, centred on a point there: the zoom now, unless that would
    * show the whole map as a speck */
  private def openingZoom(newView: Int): Int =
    atlas.extent(newView).fold(map.getZoom().toInt)(area => Math.max(map.getZoom().toInt, fittingZoom(area)))

  /** Centres the map on a point in the game world, on its map and floor, at the zoom, whether
    * that's in or out */
  def jump(point: WorldPoint, zoom: Int): Unit =
    move { () =>
      movedByPlayer = true
      val (newView, shown) = atlas.project(point)
      switchTo(newView, shown.plane)
      map.setView(centre(shown), zoom.toDouble, new ViewOptions { animate = false })
    }

  /** Centres the map on a point as the map shows it, on its floor, zoomed in at least as far as the
    * zoom */
  private def showOn(newView: Int, point: WorldPoint, zoom: Int): Unit =
    move { () =>
      switchTo(newView, point.plane)
      map.setView(centre(point), Math.max(map.getZoom(), zoom.toDouble), new ViewOptions { animate = false })
    }

  /** Moves the map, or waits to until it has finished zooming, as Leaflet ignores or undoes a move
    * made during the animation. Only the last move asked for meanwhile is made. */
  private def move(change: () => Unit): Unit = {
    moves += 1
    if (zooming) waiting = Some(change)
    else {
      lastMove = Some((change, dom.window.performance.now()))
      change()
    }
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
    move(() => followNow())

  private def followNow(): Unit =
    for {
      focus <- focus
      located = MapScene.framing(plan, focus)
      primary <- located.headOption
      size = map.getSize() if size.x > 0 && size.y > 0
    } {
      movedByPlayer = false
      val points = located.map(_.point)
      floors.retry(force = false): Unit
      val mapChanged = primary.view != view
      switchTo(primary.view, primary.point.plane)
      Camera.follow(points, area(map.getBounds()), pxPerTile, Camera.Size(size.x, size.y)) match {
        // The view's bounds were on the other map, so they say nothing about this one. Its zoom may
        // have been the overview's, which would show the new map as a speck.
        case _ if mapChanged =>
          map.fitBounds(bounds(Area.around(points)), new FitBoundsOptions {
            animate = false
            padding = js.Tuple2(stepsPadding, stepsPadding)
            maxZoom = Math.max(map.getZoom(), TileKey.nativeZoom.toDouble)
          })
        case Move.Stay => ()
        case Move.Pan(x, y) => map.setView(latLng(x, y), map.getZoom(), new ViewOptions { animate = false })
        case Move.Fit(route) =>
          map.fitBounds(bounds(route), new FitBoundsOptions { animate = false; padding = js.Tuple2(stepsPadding, stepsPadding) })
      }
    }

  private def render(): Unit = if (onPage) {
    lines.clear()
    val visible = area(map.getBounds().pad(0.15))

    val shown =
      if (!stepsShown) Iterator.empty
      else scene.places.indices.iterator.filter { index =>
        val place = scene.places(index)
        place.side.view == view && visible.contains(place.anchor.x, place.anchor.y)
      }
    markers.show(scene, plane, badgesShown = map.getZoom() >= detailFromZoom, shown, index => PlaceMarkers.Marks(
      first = scene.first.contains(index),
      since = scene.since.contains(index),
      next = scene.next.contains(index),
      upcoming = scene.upcoming(index),
      badge = scene.badges.get(index),
      mapMove = scene.mapBadges.get(index).map(move => (move, atlas.name(move.otherView)))
    ))
    // Zooming merges and splits places, so a card's marker can go, or its number go to other steps. The
    // pointer can be on the card by then, rather than on the marker.
    if (popover.openKey.exists(index => !markers.isDrawn(index) || !scene.places.lift(index).exists(stepsAt(_) == previewed)))
      popover.closeUnpinned()
    // A marker that goes doesn't say that the pointer left it
    if (hovered.exists(!markers.isDrawn(_))) unhover()
    markers.highlight(highlightedPlaces)
    if (stepsShown) lines.draw(scene, view, settings.longHop, pxPerTile, visible)
    drawLinks(visible)
    showPinned()
  }

  /** The entrances on the floor on show that the game links to another map, each a folded map
    * that shows the other map when clicked. Zoomed out, they'd only be clutter. */
  private def drawLinks(visible: Area): Unit = {
    // Grows a little when zoomed in past the tiles' own size, where the game's icons under it grow
    host.style.setProperty("--link-size", s"${18 + 4 * Math.max(0, map.getZoom().toInt - TileKey.nativeZoom)}px")
    val shown =
      if (map.getZoom() < detailFromZoom) Set.empty
      else atlas.linksFrom(view).filter(link => link.from.plane == plane && visible.contains(link.from.x, link.from.y)).toSet
    links.show(shown)(drawLink)
  }

  private def drawLink(link: GameMap.Link): DrawnMarkers.Drawn = {
    val root = L.renderDetached(
      L.div(L.cls(Styles.link), PlaceMarkers.foldedMap, PlaceMarkers.label(s"To ${atlas.name(link.to.map)}", tooltip)),
      activateNow = true
    )
    // One that places a step is left for the map
    root.ref.addEventListener("click", (event: dom.MouseEvent) => if (!isPlacing(event)) {
      event.stopPropagation()
      showOn(link.to.map, WorldPoint(link.to.x, link.to.y, link.to.plane), openingZoom(link.to.map))
    })
    val marker = new Marker(centre(WorldPoint(link.from.x, link.from.y, link.from.plane)), new MarkerOptions {
      icon = MapCoords.blankIcon(root.ref)
      keyboard = false
      zIndexOffset = PlaceMarkers.underPlaces
    })
    DrawnMarkers.Drawn(marker, root)
  }

  /** Keeps a pinned card on its steps' marker, whichever that is now: zooming merges and splits
    * markers, and a change to the plan can move or remove the steps */
  private def showPinned(): Unit =
    pin.foreach { (steps, at) =>
      val members = plan.located.indices.filter(index => steps.contains(plan.located(index).step)).toSet
      PlaceVisits.pinnedPlace(scene.places, members, at) match {
        case _ if !stepsShown => unpin()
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
