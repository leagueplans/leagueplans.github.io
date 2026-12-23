package com.leagueplans.maprenderer

import com.leagueplans.common.model.GameMap.{Link, Piece, Point}
import com.leagueplans.common.model.{GameMap, GameMapLocator}
import net.runelite.cache.definitions.loaders.WorldMapDataLoader
import net.runelite.cache.region.Position
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.{ByteArrayOutputStream, DataOutputStream}

final class GameMapsReaderTest extends AnyFreeSpec with Matchers {
  "GameMapsReader" - {
    val surface = GameMap(0, "Surface", surface = true, Point(0, 0, 0, 0), List(Piece(3200, 3200, 0, 4, 3200, 3200)), List.empty)
    val dungeon = GameMap(7, "Dungeon", surface = false, Point(7, 0, 0, 0), List(Piece(2880, 9600, 0, 1, 640, 1280), Piece(2944, 9600, 0, 1, 704, 1280)), List.empty)
    val maps = List(surface, dungeon)
    val locator = GameMapLocator(maps)

    "starts a map where the game does, or in its middle if that's on another map" in {
      GameMapsReader.start(dungeon, Position(2890, 9610, 0), locator) shouldBe Point(7, 650, 1290, 0)
      GameMapsReader.start(dungeon, Position(3210, 3210, 0), locator) shouldBe Point(7, 672, 1280, 0)
    }

    "keeps the links between maps, and leaves out those within one or that lead nowhere" in {
      val (outside, inside) = (Position(3210, 3210, 0), Position(2890, 9610, 0))
      GameMapsReader.links(
        List(inside -> outside, outside -> inside, outside -> Position(3220, 3220, 0), outside -> Position(1, 1, 0)),
        maps,
        locator
      ) shouldBe List(
        Link(Point(0, 3210, 3210, 0), Point(7, 650, 1290, 0)),
        Link(Point(7, 650, 1290, 0), Point(0, 3210, 3210, 0))
      )
    }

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
