package com.leagueplans.maprenderer

import com.leagueplans.common.model.GameMap.Piece
import com.leagueplans.maprenderer.GameMapGeography.Listed
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.BitSet

final class GameMapGeographyTest extends AnyFreeSpec with Matchers {
  "GameMapGeography" - {
    "combine" - {
      val zone = Listed(3, Piece(0, 0, 0, 1, 8, 8), square = false)
      val otherMap = Listed(4, Piece(0, 0, 0, 1, 16, 16), square = false)

      "puts together what a map's pieces draw in a square, apart from other maps' and other squares'" in {
        GameMapGeography.combine(List(
          (10, 20) -> (List(square, zone, otherMap), Some(List(BitSet(1), BitSet(2), BitSet(3)))),
          (11, 20) -> (List(square), Some(List(BitSet(4))))
        )) shouldBe Map(3 -> Map((10, 20) -> BitSet(1, 2), (11, 20) -> BitSet(4)), 4 -> Map((10, 20) -> BitSet(3)))
      }

      "draws all of a square that couldn't be read" in {
        GameMapGeography.combine(List((10, 20) -> (List(zone), None))) shouldBe
          Map(3 -> Map((10, 20) -> BitSet(0 until 4096*)))
      }
    }

    "parse" - {
      "finds the tiles each kind of tile record draws, column by column" in {
        val tiles =
          List(
            // An underlay alone
            bytes(1, 0, 7),
            // Nothing
            bytes(0),
            // An underlay and an overlay
            bytes(3, 0, 9, 0, 7),
            // An underlay, two overlay layers of which the first is empty, and a decoration on each of
            // two levels
            bytes(2 | 4 | 8, 0, 7, 2, 0, 0, 0, 5, 6, 1, 0, 0, 1, 2, 3, 1, 0, 0, 4, 5, 6)
          ).flatten ++ List.fill(4096 - 4)(0.toByte)

        GameMapGeography.parse(tiles.toArray, List(square)) shouldBe Some(List(BitSet(0, 2, 3)))
      }

      "places a zone's tiles where the map shows it within the square" in {
        val zone = Listed(3, Piece(0, 0, 0, 1, 64 * 10 + 16, 64 * 20 + 40), square = false)
        // The zone's second column, third row
        val tiles = List.fill(8 + 2)(bytes(0)).flatten ++ bytes(1, 0, 7) ++ List.fill(64 - 11)(bytes(0)).flatten

        GameMapGeography.parse(tiles.toArray, List(zone)) shouldBe Some(List(BitSet((16 + 1) * 64 + 40 + 2)))
      }

      "reads each piece's tiles in turn" in {
        val zone = Listed(3, Piece(0, 0, 0, 1, 8, 8), square = false)
        val tiles = bytes(1, 0, 7) ++ List.fill(63)(0.toByte) ++ List.fill(4095)(0.toByte) ++ bytes(1, 0, 7)

        GameMapGeography.parse(tiles.toArray, List(zone, square)) shouldBe Some(List(BitSet(8 * 64 + 8), BitSet(4095)))
      }

      "allows the few bytes some files have after their tiles" in {
        GameMapGeography.parse(Array.fill(4096 + 9)(0.toByte), List(square)) shouldBe Some(List(BitSet.empty))
      }

      "reads nothing from data that doesn't fit the pieces" in {
        GameMapGeography.parse(Array.fill(4095)(0.toByte), List(square)) shouldBe None
        GameMapGeography.parse(Array.fill(4096 + 64)(0.toByte), List(square)) shouldBe None
      }
    }
  }

  private def square: Listed = Listed(3, Piece(0, 0, 0, 1, 64 * 10, 64 * 20), square = true)

  private def bytes(values: Int*): List[Byte] =
    values.map(_.toByte).toList
}
