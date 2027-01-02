package com.leagueplans.maprenderer

import com.leagueplans.gamecache.{CacheArchive, LocalArchive}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipInputStream, ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class CacheFetcherTest extends AnyFreeSpec with Matchers {
  "CacheFetcher" - {
    "fetch" - {
      def fetching[A](files: (String, String)*)(test: (CacheArchive, Path) => A): A =
        LocalArchive.serving(
          "caches.json" -> List(200 -> LocalArchive.listing),
          "caches/runescape/2807/disk.zip" -> List(200 -> zipBytes(files*))
        )(archive => TempDirectory("fetch")(test(archive, _)))

      "unpacks the newest cache, and leaves only that" in
        fetching("cache/" -> "", "cache/main_file_cache.dat2" -> "data") { (archive, into) =>
          val (entry, cache) = CacheFetcher.fetch(into, archive)

          entry.name shouldBe "cache 2807 (build 243)"
          Files.readString(cache.resolve("main_file_cache.dat2")) shouldBe "data"
          Using.resource(Files.list(into))(_.toList.asScala.toList) shouldBe List(cache)
        }

      "refuses a cache with no data file" in
        fetching("cache/main_file_cache.idx255" -> "index") { (archive, into) =>
          an[IllegalStateException] shouldBe thrownBy(CacheFetcher.fetch(into, archive))
        }
    }

    "unzip" - {
      "extracts the cache's files" in
        TempDirectory("unzip") { into =>
          CacheFetcher.unzip(zip("cache/" -> "", "cache/main_file_cache.dat2" -> "data", "cache/main_file_cache.idx255" -> "index"), into)

          Files.readString(into.resolve("cache/main_file_cache.dat2")) shouldBe "data"
          Files.readString(into.resolve("cache/main_file_cache.idx255")) shouldBe "index"
        }

      "refuses a file that isn't part of a cache" in
        TempDirectory("unzip") { into =>
          List("cache/index.html", "main_file_cache.dat2", "../escaped", "cache/../../main_file_cache.dat2").foreach(name =>
            an[IllegalStateException] shouldBe thrownBy(CacheFetcher.unzip(zip(name -> "data"), into))
          )
          Files.exists(into.resolve("../escaped")) shouldBe false
        }

      "stops at the size limit" in
        TempDirectory("unzip") { into =>
          an[IllegalStateException] shouldBe thrownBy(
            CacheFetcher.unzip(zip("cache/main_file_cache.dat2" -> "x" * 60, "cache/main_file_cache.idx0" -> "x" * 60), into, limit = 100)
          )
        }
    }
  }

  private def zip(files: (String, String)*): ZipInputStream =
    ZipInputStream(ByteArrayInputStream(zipBytes(files*)))

  private def zipBytes(files: (String, String)*): Array[Byte] = {
    val bytes = ByteArrayOutputStream()
    val out = ZipOutputStream(bytes)
    files.foreach { (name, contents) =>
      out.putNextEntry(ZipEntry(name))
      out.write(contents.getBytes)
      out.closeEntry()
    }
    out.close()
    bytes.toByteArray
  }
}
