package com.leagueplans.gamecache

import com.leagueplans.gamecache.CacheArchive.Entry
import io.circe.Json
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import java.nio.file.Files
import java.time.Instant

final class CacheArchiveTest extends AnyFreeSpec with Matchers {
  // Declared before the tests that use them, or -Wsafe-init warns
  private val earlier = "2026-09-16T10:30:00Z"
  private val later = "2026-09-23T10:30:00Z"

  "CacheArchive" - {
    "Entry" - {
      "is named by its ID and build" in {
        Entry(2772, Some(242), Instant.parse(later)).name shouldBe "cache 2772 (build 242)"
        Entry(1, None, Instant.parse(later)).name shouldBe "cache 1 (an unknown build)"
      }
    }

    "newest" - {
      "reads the archive's entries" in {
        // An entry from caches.json as it was on 2026-09-27
        val json =
          """[{"id":2719,"scope":"runescape","game":"oldschool","environment":"live","language":"en",
            |"builds":[{"major":240,"minor":null}],"timestamp":"2026-09-23T10:30:04.572320Z","sources":["Jagex"],
            |"valid_indexes":25,"indexes":25,"valid_groups":117560,"groups":117560,"valid_keys":0,"keys":0,
            |"size":191258664,"blocks":438852,"disk_store_valid":true,"hidden":false}]""".stripMargin

        CacheArchive.newest(json) shouldBe Some(Entry(2719, Some(240), Instant.parse("2026-09-23T10:30:04.572320Z")))
      }

      "reads a cache with no known build" in {
        CacheArchive.newest(listing(entry(id = 1, at = earlier, "builds" -> Json.arr()))) shouldBe
          Some(Entry(1, None, Instant.parse(earlier)))
      }

      "picks the most recent cache" in {
        CacheArchive.newest(listing(entry(id = 2, at = later), entry(id = 1, at = earlier))).map(_.id) shouldBe Some(2)
      }

      "skips caches that aren't the live game's" in {
        CacheArchive.newest(listing(
          entry(id = 1, at = earlier),
          entry(id = 2, at = later, "environment" -> Json.fromString("beta")),
          entry(id = 3, at = later, "game" -> Json.fromString("runescape")),
          entry(id = 4, at = later, "scope" -> Json.fromString("fan"))
        )).map(_.id) shouldBe Some(1)
      }

      "skips caches that are incomplete, or that can't be downloaded as files" in {
        CacheArchive.newest(listing(
          entry(id = 1, at = earlier),
          entry(id = 2, at = later, "valid_groups" -> Json.fromInt(99)),
          entry(id = 3, at = later, "valid_indexes" -> Json.fromInt(24)),
          entry(id = 4, at = later, "disk_store_valid" -> Json.False)
        )).map(_.id) shouldBe Some(1)
      }

      "skips caches the archive is still processing" in {
        val processing = List("valid_indexes", "indexes", "valid_groups", "groups", "valid_keys", "keys", "size", "blocks", "disk_store_valid")
          .map(_ -> Json.Null)
        CacheArchive.newest(listing(entry(id = 1, at = earlier), entry(id = 2, at = later, processing*))).map(_.id) shouldBe
          Some(1)
      }

      "skips caches with no timestamp" in {
        CacheArchive.newest(listing(entry(id = 1, at = earlier), entry(id = 2, at = later, "timestamp" -> Json.Null)))
          .map(_.id) shouldBe Some(1)
      }

      "is empty when there's no cache to use" in {
        CacheArchive.newest(listing(entry(id = 1, at = earlier, "environment" -> Json.fromString("beta")))) shouldBe None
      }
    }

    "findNewest" - {
      "downloads the listing" in
        LocalArchive.serving("caches.json" -> List(200 -> listing(entry(id = 1, at = earlier)).getBytes)) { archive =>
          archive.findNewest() shouldBe Entry(1, Some(240), Instant.parse(earlier))
        }

      "fails when the archive has no cache to use" in
        LocalArchive.serving("caches.json" -> List(200 -> listing().getBytes)) { archive =>
          an[IllegalStateException] shouldBe thrownBy(archive.findNewest())
        }
    }

    "download" - {
      def serving[A](responses: (Int, String)*)(test: CacheArchive => A): A =
        LocalArchive.serving("file" -> responses.map((status, body) => status -> body.getBytes).toList)(test)

      def download(archive: CacheArchive): String =
        String(archive.download("file", limit = 100))

      "gives a cache's file" in
        LocalArchive.serving("caches/runescape/12/archives/2/groups/10.dat" -> List(200 -> "items".getBytes)) { archive =>
          String(archive.download(Entry(12, None, Instant.parse(later)), "archives/2/groups/10.dat", limit = 100)) shouldBe "items"
        }

      "writes the body to a file, replacing a longer one left by an earlier download" in {
        val file = Files.createTempFile("download", null)
        try {
          Files.writeString(file, "a longer listing")
          serving(200 -> "listing")(_.download("file", limit = 100, file))
          Files.readString(file) shouldBe "listing"
        } finally Files.delete(file)
      }

      "retries after a server error" in
        serving(503 -> "", 429 -> "", 200 -> "listing")(download(_) shouldBe "listing")

      "gives up after three attempts" in
        serving(503 -> "", 503 -> "", 503 -> "", 200 -> "listing") { archive =>
          an[IOException] shouldBe thrownBy(download(archive))
        }

      "doesn't retry a request the archive refuses" in
        serving(404 -> "", 200 -> "listing") { archive =>
          an[IllegalStateException] shouldBe thrownBy(download(archive))
        }

      "refuses a body larger than the limit, without retrying" in
        serving(200 -> "x" * 101, 200 -> "listing") { archive =>
          an[IllegalStateException] shouldBe thrownBy(download(archive))
        }
    }
  }

  /** A complete live cache in `caches.json`, with any fields replaced */
  private def entry(id: Int, at: String, replaced: (String, Json)*): Json =
    Json.obj(
      "id" -> Json.fromInt(id),
      "scope" -> Json.fromString("runescape"),
      "game" -> Json.fromString("oldschool"),
      "environment" -> Json.fromString("live"),
      "builds" -> Json.arr(Json.obj("major" -> Json.fromInt(240), "minor" -> Json.Null)),
      "timestamp" -> Json.fromString(at),
      "valid_indexes" -> Json.fromInt(25),
      "indexes" -> Json.fromInt(25),
      "valid_groups" -> Json.fromInt(100),
      "groups" -> Json.fromInt(100),
      "valid_keys" -> Json.fromInt(0),
      "keys" -> Json.fromInt(0),
      "size" -> Json.fromInt(1000),
      "blocks" -> Json.fromInt(10),
      "disk_store_valid" -> Json.True
    ).deepMerge(Json.obj(replaced*))

  private def listing(entries: Json*): String =
    Json.arr(entries*).noSpaces
}
