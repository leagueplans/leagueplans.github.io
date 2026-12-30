package com.leagueplans.maprenderer

import com.leagueplans.gamecache.CacheArchive
import org.slf4j.LoggerFactory

import java.io.{InputStream, OutputStream}
import java.nio.file.{Files, Path}
import java.util.zip.ZipInputStream
import scala.util.Using

/** Downloads the whole of the game's newest cache, and unpacks it for the cache library to read.
  *
  * What's downloaded isn't trusted, so only the cache's own files are unpacked, up to a limit.
  */
object CacheFetcher {
  private val logger = LoggerFactory.getLogger(getClass)

  // Each limit is several times what it needs to be as of 2026-11: a cache's disk.zip is 213 MB, and
  // the cache 253 MB in 27 files.
  private val maxDownloadBytes = 1L << 30
  private val maxCacheBytes = 2L << 30

  /** The folder in `disk.zip` that holds the cache */
  private val cacheFolder = "cache"
  /** The files a cache in the `.dat2`/`.idx` format has, which are all that's unpacked */
  private val cacheFile = s"""$cacheFolder/main_file_cache\\.(dat2|idx\\d{1,3})""".r

  /** Downloads the newest cache into the directory.
    *
    * @return the cache, and the folder holding its `main_file_cache.dat2`
    */
  def fetch(into: Path, archive: CacheArchive = CacheArchive()): (CacheArchive.Entry, Path) = {
    Files.createDirectories(into)
    val entry = archive.findNewest()

    logger.info(s"Downloading ${entry.describe}")
    val zip = into.resolve(s"${entry.id}.zip")
    archive.download(entry, "disk.zip", maxDownloadBytes, zip)
    Using.resource(ZipInputStream(Files.newInputStream(zip)))(unzip(_, into))
    Files.delete(zip)

    val cache = into.resolve(cacheFolder)
    if (!Files.exists(cache.resolve("main_file_cache.dat2")))
      throw IllegalStateException(s"The download of ${entry.describe} has no main_file_cache.dat2")
    (entry, cache)
  }

  /** Extracts the cache's files, refusing any other file and stopping at the size limit */
  private[maprenderer] def unzip(zip: ZipInputStream, into: Path, limit: Long = maxCacheBytes): Unit = {
    val buffer = new Array[Byte](1 << 16)
    val _ = Iterator.continually(zip.getNextEntry).takeWhile(_ != null).foldLeft(0L) { (unpacked, entry) =>
      entry.getName match {
        case name if name == s"$cacheFolder/" => unpacked
        case cacheFile(_) =>
          val target = into.resolve(entry.getName)
          Files.createDirectories(target.getParent)
          Using.resource(Files.newOutputStream(target))(copy(zip, _, buffer, unpacked, limit))
        case name => throw IllegalStateException(s"The zip has a file that isn't part of a cache: $name")
      }
    }
  }

  /** @return how many bytes have been unpacked, including these */
  private def copy(in: InputStream, out: OutputStream, buffer: Array[Byte], unpacked: Long, limit: Long): Long =
    Iterator.continually(in.read(buffer)).takeWhile(_ != -1).foldLeft(unpacked) { (total, read) =>
      if (total + read > limit) throw IllegalStateException(s"The cache is larger than its limit of ${limit >> 20} MB")
      out.write(buffer, 0, read)
      total + read
    }
}
