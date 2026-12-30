package com.leagueplans.gamecache

import com.sun.net.httpserver.HttpServer

import java.net.{InetAddress, InetSocketAddress, URI}
import java.time.Duration
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*
import scala.util.Using

object LocalArchive {
  /** A `caches.json` with one cache, and the paths of the files that hold its items */
  val listing: Array[Byte] =
    """[{"id":2807,"scope":"runescape","game":"oldschool","environment":"live","language":"en",
      |"builds":[{"major":243,"minor":null}],"timestamp":"2026-12-16T13:45:05.524377Z","sources":["Jagex"],
      |"valid_indexes":25,"indexes":25,"valid_groups":121866,"groups":121866,"valid_keys":0,"keys":0,
      |"size":215556302,"blocks":488709,"disk_store_valid":true,"hidden":false}]""".stripMargin.getBytes
  val indexPath: String = "caches/runescape/2807/archives/255/groups/2.dat"
  val itemsPath: String = "caches/runescape/2807/archives/2/groups/10.dat"

  /** Runs `test` with an archive on a local port, which answers each request for a path with the
    * next of its responses, and one for any other path with a 404 */
  def serving[A](responses: (String, List[(Int, Array[Byte])])*)(test: CacheArchive => A): A =
    servingAt(responses*)((address, _) => test(CacheArchive(address, Duration.ZERO)))

  /** As above, but gives the address, for tests that have other clients, and the paths requested so
    * far, in order */
  def servingAt[A](responses: (String, List[(Int, Array[Byte])])*)(test: (URI, () => List[String]) => A): A = {
    val remaining = responses.map((path, answers) => s"/$path" -> ConcurrentLinkedQueue(answers.asJava)).toMap
    val requested = ConcurrentLinkedQueue[String]()
    val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
    server.createContext("/", exchange => {
      val path = exchange.getRequestURI.getPath
      requested.add(path.stripPrefix("/"))
      val (status, body) =
        remaining.get(path).map(_.remove()).getOrElse(404 -> Array.empty[Byte])
      exchange.sendResponseHeaders(status, if (body.isEmpty) -1 else body.length)
      Using.resource(exchange.getResponseBody)(_.write(body))
    })
    server.start()
    try test(URI.create(s"http://localhost:${server.getAddress.getPort}/"), () => requested.asScala.toList)
    finally server.stop(0)
  }
}
