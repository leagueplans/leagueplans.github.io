package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileIndex
import com.leagueplans.uicommon.facades.leaflet.{LeafletMap, TileEvent}
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import io.circe.Json
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.collection.mutable
import scala.concurrent.Future

object Floors {
  /** The tile indexes asked for so far, by where their tiles are. Shared by every map, as each step's
    * small map is a new one. */
  private val indexes = mutable.Map.empty[String, MapFile[PlaneTiles.Tiles]]

  private def index(base: String): MapFile[PlaneTiles.Tiles] =
    indexes.getOrElseUpdate(base, PlaneTiles.index(base))

  /** What's become of the pictures asked for of the view on show */
  private final case class Pictures(loaded: Boolean, failed: Boolean)

  private[map] def readIndex(json: Json): Option[PlaneTiles.Tiles] =
    json.as[TileIndex].toOption.map(_.tiles.view.mapValues(_.toSet).toMap)

  /** How many floors a view has imagery for, counting those beneath one that does */
  private[map] def drawn(tiles: PlaneTiles.Tiles): Int =
    tiles.collect { case (layer, positions) if positions.nonEmpty => layer.plane + 1 }.maxOption.getOrElse(1)

  /** How many floors to offer. The game's data allows some maps floors that have nothing on them.
    *
    * @param allowed how many the game's data allows
    * @param drawn how many have imagery, if that's known
    * @param current the floor on show, which is always offered, as a step can be on one with no imagery
    */
  def offered(allowed: Int, drawn: Option[Int], current: Int): Int =
    drawn.fold(allowed)(_.min(allowed)).max(current + 1)
}

/** The map's imagery for the view and floor on show. Upper floors are sparse, so the ground floor
  * stays underneath them, faded, to keep one's bearings.
  *
  * A view's tiles aren't shown until its tile index has loaded, or failed to. Each index is kept
  * once it has loaded. One that failed is asked for again when its view is next shown, as [[MapFile]]
  * says.
  */
final class Floors(map: LeafletMap) {
  import Floors.{Pictures, index}

  private val base = Var(Option.empty[String])
  private var plane = 0
  private var ground = Option.empty[PlaneTiles]
  /** The floor on show, when that isn't the ground */
  private var upper = Option.empty[PlaneTiles]
  /** Whether the tiles on show were drawn without their index, so each is asked for, whether it exists
    * or not */
  private var withoutIndex = false
  /** When a picture that the index lists last couldn't be had, if any on show couldn't */
  private var picturesFailedAt = Option.empty[Double]
  private val pictures = Var(Pictures(loaded = false, failed = false))

  /** Whether none of the pictures asked for could be had, so there's nothing to see */
  val nothingLoaded: Signal[Boolean] =
    pictures.signal.map(pictures => pictures.failed && !pictures.loaded).distinct

  /** Whether the index of the view on show couldn't be loaded */
  val indexFailed: Signal[Boolean] =
    base.signal.flatMapSwitch(_.fold(Signal.fromValue(false))(index(_).state.map(_.hasFailed)))

  /** How many floors of the view on show have imagery, once its index has loaded */
  val drawn: Signal[Option[Int]] =
    base.signal.flatMapSwitch(
      _.fold(Signal.fromValue(Option.empty[Int]))(index(_).state.map(_.toOption.map(Floors.drawn)))
    )

  /** @param newBase where the view's tiles are, as [[PlaneTiles.base]] says */
  def show(newBase: String, newPlane: Int): Unit =
    if (!base.now().contains(newBase) || newPlane != plane) {
      val baseChanged = !base.now().contains(newBase)
      base.set(Some(newBase))
      plane = newPlane
      if (baseChanged) {
        clear()
        index(newBase).load().foreach(_ => if (base.now().contains(newBase)) refresh())
      } else if (ground.nonEmpty)
        refresh()
    }

  /** Asks again for what couldn't be loaded of the view on show, such as when the map is opened again
    * or moves: the index, if its tiles were drawn without it, or else any pictures
    *
    * @param force asks even if they've only just failed to load
    */
  def retry(force: Boolean): Future[Unit] =
    base.now().filter(_ => withoutIndex) match {
      case None =>
        val isDue = picturesFailedAt.exists(dom.window.performance.now() - _ >= MapFile.retryDelay.toMillis)
        if (isDue || (force && picturesFailedAt.nonEmpty)) {
          picturesFailedAt = None
          (ground ++ upper).foreach(_.redraw())
        }
        Future.unit
      case Some(current) =>
        index(current).load(force).map(result => if (result.nonEmpty && base.now().contains(current)) refresh())
    }

  /** Which tiles a view has, as [[PlaneTiles.base]] says where they are */
  def tiles(base: String): Future[PlaneTiles.Available] =
    index(base).load()

  /** Takes the tiles off the map, and draws no more when an index that's still loading arrives. Call it
    * before the map itself is removed, as Leaflet can't add tiles to a map that's gone. */
  def remove(): Unit = {
    base.set(None)
    clear()
  }

  private def clear(): Unit = {
    (ground ++ upper).foreach(_.remove())
    ground = None
    upper = None
    withoutIndex = false
    picturesFailedAt = None
    pictures.set(Pictures(loaded = false, failed = false))
  }

  private def layer(base: String, plane: Int, available: PlaneTiles.Available): PlaneTiles = {
    val tiles = new PlaneTiles(base, plane, available)
    tiles.on[TileEvent]("tileerror", _ => {
      // Without an index, some of those asked for don't exist
      if (available.nonEmpty) picturesFailedAt = Some(dom.window.performance.now())
      pictures.update(_.copy(failed = true))
    })
    // What's shown in place of a missing picture counts as loading too
    tiles.on[TileEvent]("tileload", event =>
      if (!PlaneTiles.isBlank(event.tile.src)) pictures.update(_.copy(loaded = true))
    )
    tiles.addTo(map)
  }

  private def refresh(): Unit =
    base.now().foreach { base =>
      val available = index(base).loaded
      if (withoutIndex && available.nonEmpty) clear()
      withoutIndex = available.isEmpty
      if (ground.isEmpty) ground = Some(layer(base, plane = 0, available))
      upper.foreach(_.remove())
      upper = Option.when(plane > 0)(layer(base, plane, available))
      ground.foreach(_.setOpacity(if (plane > 0) 0.45 else 1))
    }
}
