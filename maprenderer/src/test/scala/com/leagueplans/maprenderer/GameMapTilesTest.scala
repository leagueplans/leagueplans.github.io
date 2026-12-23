package com.leagueplans.maprenderer

import com.leagueplans.common.model.GameMap.{Piece, Point}
import com.leagueplans.common.model.{GameMap, GameMaps, TileIndex, TileKey}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.awt.image.BufferedImage
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO
import scala.collection.immutable.BitSet

final class GameMapTilesTest extends AnyFreeSpec with Matchers {
  "GameMapTiles" - {
    "draw" - {
      "copies a square to where the map shows it, its lowest level as the ground floor" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 2), colour = 0xFF112233)
          val map = dungeon(squares = List(Piece(45 * 64, 83 * 64, 2, 1, 10 * 64, 20 * 64)))

          val tiles = GameMapTiles.draw(out, map, floor = 0).toMap
          tiles.keySet shouldBe Set(TileKey.ofRegion(10, 20, 0))
          colours(tiles(TileKey.ofRegion(10, 20, 0))) shouldBe Set(0xFF112233)
        }

      "copies a zone into its place in the tile, counting rows from the north" in
        TempDirectory("maps") { out =>
          val source = BufferedImage(TileKey.size, TileKey.size, BufferedImage.TYPE_INT_ARGB)
          // The zone at the south-west corner of the region: the bottom-left 32 px
          for (x <- 0 until 32; y <- 224 until 256) source.setRGB(x, y, 0xFF445566)
          write(out, TileKey.ofRegion(50, 50, 0), source)
          // Shown as the north-east zone of another region
          val map = dungeon(zones = List(Piece(50 * 64, 50 * 64, 0, 1, 60 * 64 + 56, 60 * 64 + 56)))

          val tile = GameMapTiles.draw(out, map, floor = 0).toMap.apply(TileKey.ofRegion(60, 60, 0))
          tile.getRGB(224, 0) shouldBe 0xFF445566
          tile.getRGB(255, 31) shouldBe 0xFF445566
          tile.getRGB(223, 0) shouldBe 0
          tile.getRGB(224, 32) shouldBe 0
        }

      "draws nothing on a floor beyond a piece's levels, or from a region with no tile" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 0), colour = 0xFF112233)
          // The world has something above the first piece, which the map doesn't show
          region(out, TileKey.ofRegion(45, 83, 1), colour = 0xFF445566)
          val map = dungeon(squares = List(Piece(45 * 64, 83 * 64, 0, 1, 0, 0), Piece(0, 0, 0, 2, 64, 0)))

          GameMapTiles.draw(out, map, floor = 1).toMap shouldBe Map.empty
        }

      "copies the bridges of a level above the ground from the plane below, where the world draws them" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 0), colour = 0xFF112233)
          region(out, TileKey.ofRegion(45, 83, 1), colour = 0xFF445566)
          val map = dungeon(squares = List(Piece(45 * 64, 83 * 64, 1, 1, 10 * 64, 20 * 64)))
          // The square's south-west tile
          val bridges = (x: Int, y: Int) => x == 45 * 64 && y == 83 * 64

          val tile = GameMapTiles.draw(out, map, floor = 0, bridges = bridges).toMap.apply(TileKey.ofRegion(10, 20, 0))
          tile.getRGB(0, 63 * 4) shouldBe 0xFF112233
          tile.getRGB(4, 63 * 4) shouldBe 0xFF445566
          tile.getRGB(0, 62 * 4) shouldBe 0xFF445566
        }

      "clears the tiles the game doesn't draw, apart from those within two tiles of one it does" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 0), colour = 0xFF112233)
          val map = dungeon(squares = List(Piece(45 * 64, 83 * 64, 0, 1, 10 * 64, 20 * 64)))
          // Only the tile 30 east and 40 north of the square's corner
          val drawn = Map((10, 20) -> BitSet(30 * 64 + 40))

          val tile = GameMapTiles.draw(out, map, floor = 0, Some(drawn)).toMap.apply(TileKey.ofRegion(10, 20, 0))
          def at(x: Int, y: Int): Int = tile.getRGB(x * 4 + 1, (63 - y) * 4 + 1)
          at(30, 40) shouldBe 0xFF112233
          at(28, 42) shouldBe 0xFF112233
          at(27, 40) shouldBe 0
          at(30, 43) shouldBe 0
          at(0, 0) shouldBe 0
        }

      "keeps the tiles beside one the game draws in the next display square" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 0), colour = 0xFF112233)
          val map = dungeon(squares = List(Piece(45 * 64, 83 * 64, 0, 1, 10 * 64, 20 * 64)))
          // The first tile of the square to the east
          val drawn = Map((10, 20) -> BitSet.empty, (11, 20) -> BitSet(0))

          val tile = GameMapTiles.draw(out, map, floor = 0, Some(drawn)).toMap.apply(TileKey.ofRegion(10, 20, 0))
          tile.getRGB(63 * 4, 63 * 4) shouldBe 0xFF112233
          tile.getRGB(61 * 4, 63 * 4) shouldBe 0
        }
    }

    "drawElsewhere" - {
      "clears what a map shows on the plane, but not what it shows on others" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 0), colour = 0xFF112233)
          region(out, TileKey.ofRegion(46, 83, 0), colour = 0xFF112233)
          region(out, TileKey.ofRegion(46, 83, 1), colour = 0xFF112233)
          val map = dungeon(squares = List(Piece(46 * 64, 83 * 64, 0, 1, 10 * 64, 20 * 64)))
          TileIndexFile.write(out)

          val ground = GameMapTiles.drawElsewhere(out, GameMaps(List(map), List.empty), plane = 0).toMap
          ground.keySet shouldBe Set(TileKey.ofRegion(45, 83, 0), TileKey.ofRegion(46, 83, 0))
          colours(ground(TileKey.ofRegion(45, 83, 0))) shouldBe Set(0xFF112233)
          // Only the edge beside the world that's left
          val shown = ground(TileKey.ofRegion(46, 83, 0))
          shown.getRGB(1, 1) shouldBe 0xFF112233
          shown.getRGB(1 * 4 + 1, 1) shouldBe 0xFF112233
          shown.getRGB(2 * 4 + 1, 1) shouldBe 0
          GameMapTiles.drawElsewhere(out, GameMaps(List(map), List.empty), plane = 1).toMap.keySet shouldBe
            Set(TileKey.ofRegion(46, 83, 1))
        }
    }

    "write" - {
      "writes each map in its own directory, with its zooms and index, and what no map shows as elsewhere" in
        TempDirectory("maps") { out =>
          region(out, TileKey.ofRegion(45, 83, 0), colour = 0xFF112233)
          region(out, TileKey.ofRegion(50, 150, 0), colour = 0xFF445566)
          TileIndexFile.write(out)
          val surface = GameMap(0, "Surface", surface = true, Point(0, 0, 0, 0), List(Piece(45 * 64, 83 * 64, 0, 4, 45 * 64, 83 * 64)), List.empty)
          val map = dungeon(squares = List(Piece(45 * 64, 83 * 64, 0, 1, 10 * 64, 20 * 64)))

          // One tile at each zoom
          val zooms = TileKey.nativeZoom - TileKey.minZoom + 1
          GameMapTiles.write(out, GameMaps(List(surface, map), List.empty), drawn = Map.empty, bridges = (_, _) => false) shouldBe
            List(0 -> zooms, 7 -> zooms, GameMaps.elsewhere -> zooms)
          Files.exists(out.resolve(GameMaps.directory(0)).resolve(TileKey.ofRegion(45, 83, 0).path)) shouldBe true
          Files.exists(out.resolve(GameMaps.directory(GameMaps.elsewhere)).resolve(TileKey.ofRegion(50, 150, 0).path)) shouldBe true
          val directory = out.resolve(GameMaps.directory(7))
          Files.exists(directory.resolve(TileKey.ofRegion(10, 20, 0).path)) shouldBe true
          Files.exists(directory.resolve(TileKey.ofRegion(10, 20, 0).parent.path)) shouldBe true
          Files.exists(directory.resolve(TileIndex.fileName)) shouldBe true
        }
    }
  }

  private def dungeon(squares: List[Piece] = List.empty, zones: List[Piece] = List.empty): GameMap =
    GameMap(7, "Dungeon", surface = false, Point(7, 0, 0, 0), squares, zones)

  private def region(out: Path, key: TileKey, colour: Int): Unit = {
    val image = BufferedImage(TileKey.size, TileKey.size, BufferedImage.TYPE_INT_ARGB)
    for (x <- 0 until TileKey.size; y <- 0 until TileKey.size) image.setRGB(x, y, colour)
    write(out, key, image)
  }

  private def write(out: Path, key: TileKey, image: BufferedImage): Unit = {
    val file = out.resolve(key.path)
    Files.createDirectories(file.getParent)
    ImageIO.write(image, "png", file.toFile): Unit
  }

  private def colours(image: BufferedImage): Set[Int] =
    (for (x <- 0 until image.getWidth; y <- 0 until image.getHeight) yield image.getRGB(x, y)).toSet
}
