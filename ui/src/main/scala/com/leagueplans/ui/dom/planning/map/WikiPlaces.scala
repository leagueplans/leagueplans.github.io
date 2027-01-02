package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The places on the wiki's location, activity and shop pages, from the game-data repository, which
  * fill the gaps in the game's own place names */
object WikiPlaces {
  /** Search works without them, on the game's places */
  private[map] lazy val file: MapFile[Vector[Place]] =
    MapFile.from(Url.value)(GamePlaces.read)

  /** The game's places, then the wiki's that the game has no place by the same name for */
  def merge(game: Vector[Place], wiki: Vector[Place]): Vector[Place] = {
    val names = game.map(place => PlaceMatcher.normalise(place.name)).toSet
    game ++ wiki.filterNot(place => names.contains(PlaceMatcher.normalise(place.name)))
  }

  /** Only used lazily, since the import can only be resolved by Vite, not in tests */
  private object Url {
    @js.native @JSImport("@gameData/wikiPlaces.json?url", JSImport.Default)
    def value: String = js.native
  }
}
