package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The places on the wiki's location, activity and shop pages, scraped into the app's data, which fill
  * the gaps in the game's own place names */
object WikiPlaces {
  /** Loaded on first use. Empty if they can't be loaded, since search works without them. */
  lazy val all: Future[Vector[Place]] =
    FetchJson(Url.value).map(_.fold(Vector.empty)(GamePlaces.read))

  /** The game's places, then the wiki's that the game has no place by the same name for */
  def merge(game: Vector[Place], wiki: Vector[Place]): Vector[Place] = {
    val names = game.map(place => PlaceMatcher.normalise(place.name)).toSet
    game ++ wiki.filterNot(place => names.contains(PlaceMatcher.normalise(place.name)))
  }

  /** Imported dynamically, since the import can only be resolved by Vite, not in tests */
  private object Url {
    @js.native @JSImport("/data/wikiPlaces.json?url", JSImport.Default)
    def value: String = js.native
  }
}
