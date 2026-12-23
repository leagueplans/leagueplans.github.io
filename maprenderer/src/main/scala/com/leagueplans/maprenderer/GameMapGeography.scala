package com.leagueplans.maprenderer

import com.leagueplans.common.model.GameMap.Piece
import net.runelite.cache.IndexType
import net.runelite.cache.fs.Store

import java.nio.ByteBuffer
import scala.collection.immutable.BitSet
import scala.util.Try

/** Which tiles each of the game's maps draws, read from the game's own map data.
  *
  * Our tiles are drawn from the world's regions, which hold more than the game's maps show: a
  * region can hold parts of two maps, and the map dumper draws a floor's bridges onto the floor
  * below, so a piece of one map can appear in another. The game draws each map from data of its
  * own, in the cache's world map geography, which says what every tile of every map shows.
  *
  * That data has one file per display square, the 64 × 64 square of a map's own coordinates, and
  * maps share display coordinates. A file holds the tiles of every piece shown in its square, in
  * order of map, and within a map in the order the cache lists its pieces: 64 × 64 tiles for a
  * square or 8 × 8 for a zone, column by column from the south-west. Some files end with a few
  * bytes more, whose meaning isn't known.
  */
object GameMapGeography {
  /** A piece of a map, in the order the cache lists them */
  final case class Listed(map: Int, piece: Piece, square: Boolean)

  /** The tiles one map draws in one display square: bit `x * 64 + y` for the tile `x` east and `y`
    * north of the square's south-west corner */
  type Drawn = BitSet

  /** The most bytes seen after a file's tiles */
  private val trailer = 16

  /** @return the tiles each map draws, by map and display square, and the display squares whose
    *         data couldn't be read. A map draws the whole of an unreadable square.
    */
  def read(store: Store, pieces: List[Listed]): (Map[Int, Map[(Int, Int), Drawn]], List[(Int, Int)]) = {
    val index = store.getIndex(IndexType.WORLDMAP_GEOGRAPHY)
    val bySquare = pieces.groupBy(listed => (displaySquare(listed.piece.displayX), displaySquare(listed.piece.displayY)))
    val read = bySquare.toList.map { (square, listed) =>
      val (squareX, squareY) = square
      val data = Option(index.getArchive(squareX << 8 | squareY))
        .flatMap(archive => Try(archive.decompress(store.getStorage.loadArchive(archive))).toOption)
      square -> (listed.sortBy(_.map), data.flatMap(parse(_, listed.sortBy(_.map))))
    }
    (combine(read), read.collect { case (square, (_, None)) => square }.sorted)
  }

  /** What each map draws in each display square, from what was read of every square. Where a square
    * couldn't be read, the map draws all of it. */
  private[maprenderer] def combine(
    read: List[((Int, Int), (List[Listed], Option[List[Drawn]]))]
  ): Map[Int, Map[(Int, Int), Drawn]] =
    read.flatMap { (square, result) =>
      val (listed, tiles) = result
      tiles match {
        case Some(tiles) => listed.zip(tiles).map((piece, drawn) => (piece.map, square, drawn))
        case None => listed.map(piece => (piece.map, square, BitSet(0 until 4096*)))
      }
    }
    .groupBy(_._1)
    .view.mapValues(_.groupMapReduce(_._2)(_._3)(_ | _))
    .toMap

  /** The tiles drawn by each piece, in display square coordinates, or nothing if the data doesn't
    * hold exactly the pieces' tiles */
  private[maprenderer] def parse(data: Array[Byte], pieces: List[Listed]): Option[List[Drawn]] =
    Try {
      val buffer = ByteBuffer.wrap(data)
      val drawn = pieces.map { listed =>
        val (size, west, south) =
          if (listed.square) (64, 0, 0)
          else (8, Math.floorMod(listed.piece.displayX, 64), Math.floorMod(listed.piece.displayY, 64))
        val bits = for {
          x <- 0 until size
          y <- 0 until size
          if readTile(buffer)
        } yield (west + x) * 64 + south + y
        BitSet(bits*)
      }
      Option.when(buffer.remaining() <= trailer)(drawn)
    }.toOption.flatten

  /** Reads one tile, as the game's client does, and says whether anything is drawn on it */
  private def readTile(buffer: ByteBuffer): Boolean = {
    val flags = buffer.get() & 0xFF
    if (flags == 0) false
    else if ((flags & 1) != 0) {
      // An underlay, and perhaps one overlay
      if ((flags & 2) != 0) buffer.getShort(): Unit
      buffer.getShort(): Unit
      true
    } else {
      val levels = ((flags & 24) >> 3) + 1
      buffer.getShort(): Unit
      if ((flags & 2) != 0) {
        val overlays = buffer.get() & 0xFF
        for (_ <- 0 until overlays)
          if (buffer.getShort() != 0) buffer.get(): Unit
      }
      if ((flags & 4) != 0)
        for (_ <- 0 until levels) {
          val decorations = buffer.get() & 0xFF
          buffer.position(buffer.position() + decorations * 5): Unit
        }
      true
    }
  }

  private def displaySquare(coordinate: Int): Int =
    Math.floorDiv(coordinate, 64)
}
