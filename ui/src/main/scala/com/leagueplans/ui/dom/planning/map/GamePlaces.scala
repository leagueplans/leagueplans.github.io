package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import io.circe.Json

/** The named places on the game's own world map, published with the tiles */
object GamePlaces {
  /** Search works without them, on the wiki's places */
  private[map] val file: MapFile[Vector[Place]] =
    MapFile.from(s"${PlaneTiles.root}/${Place.fileName}")(read)

  /** A place of a kind this version of the app doesn't know is skipped, as the format allows */
  private[map] def read(json: Json): Option[Vector[Place]] =
    json.asArray.map(_.flatMap(_.as[Place].toOption))
}
