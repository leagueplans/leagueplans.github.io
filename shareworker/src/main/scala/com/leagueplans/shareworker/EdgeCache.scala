package com.leagueplans.shareworker

import org.scalajs.dom.{HttpMethod, RequestInit, fetch}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.thenable2future

/** Cloudflare's copies of what's in the store. They're served in place of it for days, so have to be
  * purged when it changes. */
trait EdgeCache {
  /** Fails if the copies might still be served */
  def purge(urls: List[String]): Future[Unit]
}

object EdgeCache {
  /** For running locally, where there's no cache */
  object None extends EdgeCache {
    def purge(urls: List[String]): Future[Unit] = Future.unit
  }

  final class Live(zoneID: String, apiToken: String)(using ExecutionContext) extends EdgeCache {
    private val endpoint = s"https://api.cloudflare.com/client/v4/zones/$zoneID/purge_cache"

    def purge(urls: List[String]): Future[Unit] =
      purge(urls, attemptsLeft = 3)

    private def purge(urls: List[String], attemptsLeft: Int): Future[Unit] =
      fetch(endpoint, new RequestInit {
          method = HttpMethod.POST
          headers = js.Dictionary("Authorization" -> s"Bearer $apiToken", "Content-Type" -> "application/json")
          body = js.JSON.stringify(js.Dynamic.literal(files = js.Array(urls*)))
        })
        .flatMap(response =>
          if (response.ok) Future.unit
          else Future.failed(RuntimeException(s"Purging the cache failed with status ${response.status}"))
        )
        .recoverWith { case _ if attemptsLeft > 1 => purge(urls, attemptsLeft - 1) }
  }
}
