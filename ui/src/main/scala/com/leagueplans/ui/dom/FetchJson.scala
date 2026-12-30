package com.leagueplans.ui.dom

import io.circe.Json
import io.circe.scalajs.convertJsToJson
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

/** Fetches files that the page works without, so one that can't be had is nothing, not an error. They
  * include what the map loads as it goes: the tiles' indexes, the game's maps, and the places.
  */
private[dom] object FetchJson {
  /** The file's JSON, or nothing if it can't be fetched or isn't JSON */
  def apply(url: String): Future[Option[Json]] =
    dom.fetch(url).toFuture
      .flatMap(response =>
        if (response.ok) response.json().toFuture.map(convertJsToJson(_).toOption)
        else Future.successful(None)
      )
      .recover(_ => None)
}
