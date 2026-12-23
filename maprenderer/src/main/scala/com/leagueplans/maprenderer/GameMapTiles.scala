package com.leagueplans.maprenderer

import com.leagueplans.common.model.{GameMap, GameMaps, TileKey}
import com.leagueplans.maprenderer.GameMapGeography.Drawn

import java.awt.image.BufferedImage
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO
import scala.collection.mutable

/** Draws each of the game's maps' own tiles, in [[GameMaps.directory]], by copying each piece of
  * the world from the tiles already rendered at the native zoom to where the map shows it. What
  * the game's own map data says a map doesn't draw is cleared, so that a map shows only itself.
  * The surface's pieces are where they are in the world, so its tiles are the world's, cleared of
  * the dungeons and the like that other maps show.
  *
  * What none of the maps show is drawn as [[GameMaps.elsewhere]], in the world's own layout.
  */
object GameMapTiles {
  /** Game tiles per region side */
  private val regionSize = GameMap.squareSize
  /** Pixels per game tile at the native zoom */
  private val scale = TileKey.size / regionSize
  /** How far, in game tiles, a tile that isn't drawn is kept beside one that is. Icons are drawn
    * centred on a tile and spread a couple of tiles around it, so they'd otherwise be clipped
    * where a map's edge runs close by. */
  private val margin = 2

  /** @param out where the world's tiles were rendered, and where the maps' tiles go
    * @param drawn the tiles each map draws, by map and display square. A map with none given is
    *              drawn whole.
    * @param bridges whether a tile of the world is a bridge, see [[RegionRenderer.isBridge]]
    * @return how many tiles each map has, by its id
    */
  def write(
    out: Path,
    maps: GameMaps,
    drawn: Map[Int, Map[(Int, Int), Drawn]],
    bridges: (Int, Int) => Boolean
  ): List[(Int, Int)] =
    maps.maps.map(map =>
      map.id -> writeMap(out, map.id, map.floors, floor => draw(out, map, floor, drawn.get(map.id), bridges))
    ) :+ (GameMaps.elsewhere -> writeMap(out, GameMaps.elsewhere, 4, plane => drawElsewhere(out, maps, plane)))

  /** Each tile is written as soon as it's drawn, since a map can have thousands */
  private def writeMap(out: Path, id: Int, floors: Int, draw: Int => Iterator[(TileKey, BufferedImage)]): Int = {
    val directory = out.resolve(GameMaps.directory(id))
    val tiles =
      (0 until floors).toList.flatMap { floor =>
        val written = draw(floor).map { (key, image) =>
          Pyramid.write(directory, key, image)
          key
        }.toSet
        Pyramid.build(directory, written)
        written
      }
    if (tiles.isEmpty) 0 else TileIndexFile.write(directory)
  }

  /** The map's tiles at the native zoom on one of its floors, drawn one at a time. Squares are
    * drawn before zones, which are the finer detail.
    *
    * A piece's level above the ground is copied from the world's image of that plane, apart from
    * its bridges, whose floor is on the image of the plane below.
    *
    * @param drawn the tiles the map draws, by display square, or nothing to draw it whole
    * @param bridges whether a tile of the world is a bridge
    */
  def draw(
    out: Path,
    map: GameMap,
    floor: Int,
    drawn: Option[Map[(Int, Int), Drawn]] = None,
    bridges: (Int, Int) => Boolean = (_, _) => false
  ): Iterator[(TileKey, BufferedImage)] = {
    val pieces =
      (map.squares.map(_ -> regionSize) ++ map.zones.map(_ -> GameMap.zoneSize))
        .filter((piece, _) => floor < piece.levels)
        .groupBy((piece, _) => regionTile(piece.displayX, piece.displayY, floor))
    pieces.iterator.map((key, pieces) => key -> drawTile(out, key, pieces, floor, drawn, bridges))
      .filterNot((_, image) => Pixels.isEmpty(image))
  }

  /** One of a map's tiles, from the pieces it shows. A source tile is read for each display tile
    * that needs it, rather than held for them all. */
  private def drawTile(
    out: Path,
    key: TileKey,
    pieces: List[(GameMap.Piece, Int)],
    floor: Int,
    drawn: Option[Map[(Int, Int), Drawn]],
    bridges: (Int, Int) => Boolean
  ): BufferedImage = {
    val sources = mutable.Map.empty[TileKey, Option[BufferedImage]]
    val canvas = BufferedImage(TileKey.size, TileKey.size, BufferedImage.TYPE_INT_ARGB)
    for {
      (piece, size) <- pieces
      image <- source(out, sources, regionTile(piece.sourceX, piece.sourceY, piece.minLevel + floor))
    } {
      val (sourceX, sourceY) = pixel(piece.sourceX, piece.sourceY, size)
      val (displayX, displayY) = pixel(piece.displayX, piece.displayY, size)
      val width = size * scale
      val graphics = canvas.createGraphics()
      graphics.drawImage(image.getSubimage(sourceX, sourceY, width, width), displayX, displayY, null)
      graphics.dispose()

      val level = piece.minLevel + floor
      if (level > 0) {
        val below = source(out, sources, regionTile(piece.sourceX, piece.sourceY, level - 1))
        for {
          x <- 0 until size
          y <- 0 until size
          if bridges(piece.sourceX + x, piece.sourceY + y)
        } {
          val (fromX, fromY) = pixel(piece.sourceX + x, piece.sourceY + y, 1)
          val (toX, toY) = pixel(piece.displayX + x, piece.displayY + y, 1)
          val pixels = below.fold(Array.fill(scale * scale)(0))(_.getRGB(fromX, fromY, scale, scale, null, 0, scale))
          canvas.setRGB(toX, toY, scale, scale, pixels, 0, scale)
        }
      }
    }
    drawn.foreach(drawn =>
      clear(canvas, key, (x, y) => drawn.get((Math.floorDiv(x, regionSize), Math.floorDiv(y, regionSize)))
        .exists(_.contains(Math.floorMod(x, regionSize) * regionSize + Math.floorMod(y, regionSize))))
    )
    canvas
  }

  /** The world's tiles on one plane, cleared of what any of the maps show there, drawn one at a
    * time */
  def drawElsewhere(out: Path, maps: GameMaps, plane: Int): Iterator[(TileKey, BufferedImage)] = {
    val shown = shownOn(maps, plane)
    TileIndexFile.read(out)
      .iterator
      .filter(key => key.plane == plane && key.zoom == TileKey.nativeZoom)
      .flatMap { key =>
        // The tile and its neighbours, for the margin
        val sources = mutable.Map.empty[TileKey, Option[BufferedImage]]
        source(out, sources, key).map { image =>
          val canvas = BufferedImage(TileKey.size, TileKey.size, BufferedImage.TYPE_INT_ARGB)
          val graphics = canvas.createGraphics()
          graphics.drawImage(image, 0, 0, null)
          graphics.dispose()
          // Kept beside what's left of the world, but not beside the empty space around it
          clear(canvas, key, (x, y) => {
            val (regionX, regionY) = (Math.floorDiv(x, regionSize), Math.floorDiv(y, regionSize))
            val (tileX, tileY) = (Math.floorMod(x, regionSize), Math.floorMod(y, regionSize))
            !shown.get((regionX, regionY)).exists(_.contains(tileX * regionSize + tileY)) &&
              source(out, sources, TileKey.ofRegion(regionX, regionY, plane)).exists(hasPixels(_, tileX, tileY))
          })
          key -> canvas
        }
      }
      .filterNot((_, image) => Pixels.isEmpty(image))
  }

  /** The world's tiles that a map shows on a plane, by region */
  private def shownOn(maps: GameMaps, plane: Int): Map[(Int, Int), mutable.BitSet] = {
    val shown = mutable.Map.empty[(Int, Int), mutable.BitSet]
    for {
      map <- maps.maps
      (pieces, size) <- List(map.squares -> regionSize, map.zones -> GameMap.zoneSize)
      piece <- pieces if plane >= piece.minLevel && plane < piece.minLevel + piece.levels
    } {
      val tiles = shown.getOrElseUpdate((Math.floorDiv(piece.sourceX, regionSize), Math.floorDiv(piece.sourceY, regionSize)), mutable.BitSet())
      for (x <- 0 until size; y <- 0 until size)
        tiles += (Math.floorMod(piece.sourceX, regionSize) + x) * regionSize + Math.floorMod(piece.sourceY, regionSize) + y
    }
    shown.toMap
  }

  /** Clears the tiles of a native tile that aren't drawn and have nothing drawn within
    * [[margin]] of them
    *
    * @param drawn whether the tile at the given game coordinates is drawn
    */
  private def clear(canvas: BufferedImage, key: TileKey, drawn: (Int, Int) => Boolean): Unit = {
    val west = key.x * regionSize - margin
    val south = (-key.y - 1) * regionSize - margin
    // Asked once per tile, the tile and the margin around it
    val side = regionSize + 2 * margin
    val grid = Array.tabulate(side, side)((x, y) => drawn(west + x, south + y))
    val blank = Array.fill(scale * scale)(0)
    for {
      x <- 0 until regionSize
      y <- 0 until regionSize
      if !(0 to 2 * margin).exists(dx => (0 to 2 * margin).exists(dy => grid(x + dx)(y + dy)))
    } canvas.setRGB(x * scale, (regionSize - 1 - y) * scale, scale, scale, blank, 0, scale)
  }

  /** Whether anything is drawn on a game tile of a native tile */
  private def hasPixels(image: BufferedImage, x: Int, y: Int): Boolean =
    image.getRGB(x * scale, (regionSize - 1 - y) * scale, scale, scale, null, 0, scale).exists(p => (p >>> 24) != 0)

  private def source(out: Path, sources: mutable.Map[TileKey, Option[BufferedImage]], key: TileKey): Option[BufferedImage] =
    sources.getOrElseUpdate(key, Option.when(Files.exists(out.resolve(key.path)))(ImageIO.read(out.resolve(key.path).toFile)))

  /** The native tile holding the game tile */
  private def regionTile(x: Int, y: Int, plane: Int): TileKey =
    TileKey.ofRegion(Math.floorDiv(x, regionSize), Math.floorDiv(y, regionSize), plane)

  /** The top left of a piece within its region's tile, in pixels. A tile's rows run from north to
    * south, the other way to the game's y. */
  private def pixel(x: Int, y: Int, size: Int): (Int, Int) =
    (Math.floorMod(x, regionSize) * scale, (regionSize - Math.floorMod(y, regionSize) - size) * scale)
}
