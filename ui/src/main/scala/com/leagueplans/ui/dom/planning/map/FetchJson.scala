package com.leagueplans.ui.dom.planning.map

import io.circe.Json
import io.circe.scalajs.convertJsToJson
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

/** Fetches the files the map loads as it goes: the tiles' indexes, the game's maps and the places.
  * The map works without each of them, so a file that can't be had is nothing, not an error.
  */
private[map] object FetchJson {
  /** The file's JSON, or nothing if it can't be fetched or isn't JSON */
  def apply(url: String): Future[Option[Json]] =
    dom.fetch(url).toFuture
      .flatMap(response =>
        if (response.ok) response.json().toFuture.map(convertJsToJson(_).toOption)
        else Future.successful(None)
      )
      .recover(_ => None)
}
