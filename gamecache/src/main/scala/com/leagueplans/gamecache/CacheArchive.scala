package com.leagueplans.gamecache

import io.circe.{Decoder, parser}
import org.slf4j.LoggerFactory

import java.io.IOException
import java.net.URI
import java.net.http.HttpResponse.{BodyHandler, BodySubscriber, BodySubscribers}
import java.net.http.{HttpClient, HttpRequest}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.nio.file.{Path, StandardOpenOption}
import java.time.{Duration, Instant}
import java.util.concurrent.{CompletionStage, ExecutionException, Flow, TimeUnit, TimeoutException}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

object CacheArchive {
  private val logger = LoggerFactory.getLogger(getClass)

  private val address = URI.create("https://archive.openrs2.org/")
  /** The user agent all of our tools send */
  private val userAgent = "leagueplansbot (+https://github.com/leagueplans/leagueplans.github.io)"

  /** Several times what it needs to be: `caches.json` is 1.4 MB as of 2026-12 */
  private val maxListingBytes = 32L << 20
  /** For one attempt at a download, from sending the request to the last byte */
  private val attemptTimeout = Duration.ofMinutes(15)
  private val attempts = 3
  private val retryDelay = Duration.ofMinutes(1)

  /** A cache of the live game that the archive holds in full
    *
    * @param build the game's build number, which some old caches don't know
    * @param timestamp when the game first served the cache
    */
  final case class Entry(id: Int, build: Option[Int], timestamp: Instant) {
    /** Such as "cache 2772 (build 242)" */
    def name: String =
      s"cache $id (${build.fold("an unknown build")(major => s"build $major")})"

    def describe: String =
      s"cache $id (${build.fold("an unknown build")(major => s"build $major")}, archived $timestamp)"
  }

  /** Reads an entry of `caches.json`, as `None` unless it's a cache we can use: one the live game
    * served, with a known date, that the archive has finished processing and has every file of, in
    * the `.dat2`/`.idx` format that the map's renderer reads.
    */
  private val usable: Decoder[Option[Entry]] = Decoder.instance(c =>
    for {
      id <- c.get[Int]("id")
      scope <- c.get[String]("scope")
      game <- c.get[String]("game")
      environment <- c.get[String]("environment")
      build <- c.get[List[Int]]("builds")(using Decoder.decodeList(using Decoder[Int].at("major"))).map(_.headOption)
      timestamp <- c.get[Option[Instant]]("timestamp")
      // The rest are null while the archive is still processing the cache
      validIndexes <- c.get[Option[Int]]("valid_indexes")
      indexes <- c.get[Option[Int]]("indexes")
      validGroups <- c.get[Option[Int]]("valid_groups")
      groups <- c.get[Option[Int]]("groups")
      diskStoreValid <- c.get[Option[Boolean]]("disk_store_valid")
    } yield {
      val live = scope == "runescape" && game == "oldschool" && environment == "live"
      val complete = indexes.nonEmpty && validIndexes == indexes && groups.nonEmpty && validGroups == groups
      timestamp.filter(_ => live && complete && diskStoreValid.contains(true)).map(Entry(id, build, _))
    }
  )

  /** The newest cache in `caches.json` that we can use, if it lists one */
  private[gamecache] def newest(listing: String): Option[Entry] =
    parser.decode(listing)(using Decoder.decodeList(using usable))
      .fold(error => throw IllegalStateException(s"Couldn't read caches.json: $error", error), _.flatten.maxByOption(_.timestamp))

  /** Passes the body on, giving up once it passes the limit */
  private def limitedTo[T](limit: Long, makeWriter: () => BodySubscriber[T]): BodyHandler[T] = _ => {
    val writer = makeWriter()
    new BodySubscriber[T] {
      private var subscription: Flow.Subscription = scala.compiletime.uninitialized
      private var received = 0L

      def onSubscribe(subscription: Flow.Subscription): Unit = {
        this.subscription = subscription
        writer.onSubscribe(subscription)
      }

      def onNext(buffers: java.util.List[ByteBuffer]): Unit = {
        val before = received
        received += buffers.asScala.map(_.remaining().toLong).sum
        if (received <= limit) writer.onNext(buffers)
        // Only the first time, since buffers already on their way can still arrive
        else if (before <= limit) {
          subscription.cancel()
          writer.onError(IllegalStateException(s"The download is larger than its limit of ${limit >> 20} MB"))
        }
      }

      def onError(error: Throwable): Unit = writer.onError(error)
      def onComplete(): Unit = writer.onComplete()
      def getBody: CompletionStage[T] = writer.getBody
    }
  }
}

/** Downloads from the OpenRS2 archive, which keeps every cache the game has served. A new one
  * appears within hours of each game update.
  *
  * The archive is a third party's, so what it sends isn't trusted: each download is limited in size
  * and time.
  *
  * @param retryDelay before the first retry of a download, then doubling
  * @see https://archive.openrs2.org/api
  */
final class CacheArchive(address: URI = CacheArchive.address, retryDelay: Duration = CacheArchive.retryDelay) {
  import CacheArchive.*

  private val client =
    HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).connectTimeout(Duration.ofMinutes(1)).build()

  /** The newest cache of the live game */
  def findNewest(): Entry =
    newest(String(download("caches.json", maxListingBytes), StandardCharsets.UTF_8))
      .getOrElse(throw IllegalStateException("The archive lists no complete live cache"))

  /** Downloads one of a cache's files, such as `disk.zip`, retrying when the archive or the network
    * fails
    *
    * @param limit the most bytes to accept
    */
  def download(cache: Entry, path: String, limit: Long): Array[Byte] =
    download(pathOf(cache, path), limit)

  /** As above, but to a file, for a download that's too large to hold in memory */
  def download(cache: Entry, path: String, limit: Long, file: Path): Unit =
    download(pathOf(cache, path), limit, file)

  private def pathOf(cache: Entry, path: String): String =
    s"caches/runescape/${cache.id}/$path"

  private[gamecache] def download(path: String, limit: Long): Array[Byte] =
    send(path, limitedTo(limit, () => BodySubscribers.ofByteArray()))

  private[gamecache] def download(path: String, limit: Long, file: Path): Unit = {
    // Without truncating, the end of a longer file from an earlier download would be left after the body
    val options = List(StandardOpenOption.CREATE, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING)
    val _ = send(path, limitedTo(limit, () => BodySubscribers.ofFile(file, options*)))
  }

  private def send[T](path: String, bodyHandler: BodyHandler[T]): T = {
    val uri = address.resolve(path)
    retrying(uri, retryDelay) {
      val request = HttpRequest.newBuilder(uri).header("User-Agent", userAgent).build()
      val pending = client.sendAsync(request, bodyHandler)
      // The request's own timeout only lasts until the headers arrive, and a stalled body would
      // otherwise wait for the job's
      val response = Try(pending.get(attemptTimeout.toMillis, TimeUnit.MILLISECONDS)) match {
        case Success(response) => response
        case Failure(error: TimeoutException) =>
          pending.cancel(true)
          throw IOException(s"No complete response within ${attemptTimeout.toMinutes} minutes", error)
        case Failure(error: ExecutionException) => throw error.getCause
        case Failure(error) => throw error
      }
      // Server errors and rate limiting can pass. Anything else won't.
      val status = response.statusCode()
      if (status >= 500 || status == 429) throw IOException(s"HTTP $status")
      else if (status != 200) throw IllegalStateException(s"HTTP $status for $uri")
      else response.body()
    }
  }

  @tailrec
  private def retrying[T](uri: URI, delay: Duration, attempt: Int = 1)(action: => T): T =
    Try(action) match {
      case Success(result) => result
      case Failure(error: IOException) if attempt < attempts =>
        logger.warn(s"Couldn't download $uri (${error.getMessage}). Retrying in ${delay.toSeconds} seconds, attempt ${attempt + 1} of $attempts.")
        Thread.sleep(delay.toMillis)
        retrying(uri, delay.multipliedBy(2), attempt + 1)(action)
      case Failure(error) => throw error
    }
}
