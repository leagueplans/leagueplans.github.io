package com.leagueplans.maprenderer

import net.runelite.cache.IndexType
import net.runelite.cache.fs.jagex.CompressionType
import net.runelite.cache.fs.{ArchiveFiles, Container, FSFile, Store}
import net.runelite.cache.index.FileData
import net.runelite.cache.region.RegionLoader
import net.runelite.cache.util.XteaKeyManager
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import java.nio.file.Path
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class RegionRendererTest extends AnyFreeSpec with Matchers {
  private val (lumbridge, varrock) = (12850, 12853)

  "RegionRenderer" - {
    "loadSkipped" - {
      "accepts a cache whose regions all loaded" in
        TempDirectory("regions") { cache =>
          withRegions(cache, corrupt = Set.empty) { loader =>
            RegionRenderer.loadSkipped(loader)
            loader.getRegions.asScala.map(_.getRegionID).toSet shouldBe Set(lumbridge, varrock)
          }
        }

      "fails on a region that the library skipped because its data is corrupt" in
        TempDirectory("regions") { cache =>
          withRegions(cache, corrupt = Set(varrock)) { loader =>
            loader.getRegions.asScala.map(_.getRegionID).toSet shouldBe Set(lumbridge)
            an[IOException] shouldBe thrownBy(RegionRenderer.loadSkipped(loader))
          }
        }
    }
  }

  /** Writes a cache holding two empty regions, and loads them as the library does
    *
    * @param corrupt the regions whose data doesn't match the checksum the cache has for it
    */
  private def withRegions(cache: Path, corrupt: Set[Int])(test: RegionLoader => Assertion): Assertion =
    Using.resource(Store(cache.toFile)) { store =>
      val maps = store.addIndex(IndexType.MAPS.getNumber)
      // The game's map archives are found by region ID rather than by name
      maps.setNamed(false)
      List(lumbridge, varrock).foreach { id =>
        // Terrain with nothing on any tile, and no objects
        val contents = List(new Array[Byte](4 * 64 * 64 * 2), Array[Byte](0))
        val files = ArchiveFiles()
        contents.zipWithIndex.foreach { (bytes, fileID) =>
          val file = FSFile(fileID)
          file.setContents(bytes)
          files.addFile(file)
        }
        val container = Container(CompressionType.NONE, -1)
        container.compress(files.saveContents(), null)

        val archive = maps.addArchive(id)
        archive.setCrc(if (corrupt.contains(id)) container.crc + 1 else container.crc)
        archive.setFileData(contents.indices.map { fileID =>
          val file = FileData()
          file.setId(fileID)
          file
        }.toArray)
        store.getStorage.store(maps.getId, id, container.data)
      }

      val loader = RegionLoader(store, XteaKeyManager())
      loader.loadRegions()
      test(loader)
    }
}
