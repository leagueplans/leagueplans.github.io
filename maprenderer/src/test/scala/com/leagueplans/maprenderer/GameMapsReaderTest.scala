package com.leagueplans.maprenderer

import com.leagueplans.common.model.GameMap.Piece
import net.runelite.cache.definitions.loaders.WorldMapDataLoader
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.{ByteArrayOutputStream, DataOutputStream}

final class GameMapsReaderTest extends AnyFreeSpec with Matchers {
  "GameMapsReader" - {
    "keeps a map's zones in the order the cache lists them" in {
      // Out of any order a set might give them back in
      val zones = List(13, 2, 19, 7, 0, 11, 5, 17, 3, 9, 15, 1, 18, 6, 12, 4, 16, 8, 14, 10)
      val composite = GameMapsReader.composite(encode(zones), WorldMapDataLoader(true))

      composite.squares shouldBe List.empty
      composite.zones.map(GameMapsReader.piece) shouldBe zones.map(zone =>
        Piece(sourceX = 64 * 27 + 8 * (zone % 8), sourceY = 64 * 82 + 8 * (zone / 8), minLevel = 1, levels = 1, displayX = 64 * 28 + 8 * (zone % 8), displayY = 64 * 83 + 8 * (zone / 8))
      )
    }
  }

  /** A composite with no squares, the zones, and no icons, as the cache holds them since
    * revision 238 */
  private def encode(zones: List[Int]): Array[Byte] = {
    val bytes = ByteArrayOutputStream()
    val out = DataOutputStream(bytes)
    out.writeShort(0)
    out.writeShort(zones.size)
    zones.foreach { zone =>
      out.writeByte(1) // a zone
      out.writeByte(1) // its lowest level
      out.writeByte(1) // how many levels
      out.writeShort(27)
      out.writeShort(82)
      out.writeByte(zone % 8)
      out.writeByte(zone / 8)
      out.writeShort(28)
      out.writeShort(83)
      out.writeByte(zone % 8)
      out.writeByte(zone / 8)
    }
    out.writeShort(0)
    bytes.toByteArray
  }
}
