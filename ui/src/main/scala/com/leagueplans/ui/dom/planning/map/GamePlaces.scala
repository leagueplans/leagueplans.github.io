package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import io.circe.Json
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

/** The named places on the game's own world map, published with the tiles */
object GamePlaces {
  /** Loaded on first use. Empty if they can't be loaded, since the map works without them. A place
    * of a kind this version of the app doesn't know is skipped, as the format allows.
    */
  lazy val all: Future[Vector[Place]] =
    FetchJson(s"${PlaneTiles.root}/${Place.fileName}").map(_.fold(Vector.empty)(read))

  private[map] def read(json: Json): Vector[Place] =
    json.asArray.getOrElse(Vector.empty).flatMap(_.as[Place].toOption)
}
