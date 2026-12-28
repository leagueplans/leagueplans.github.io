package com.leagueplans.maprenderer

import com.leagueplans.common.model.{GameMaps, Place, TileIndex, TileKey}
import io.circe.parser

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.Comparator
import javax.imageio.ImageIO
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Publishes a finished render into the output directory, a checkout of the map tiles, changing
  * only what the render changed.
  *
  * Tiles are compared by their pixels rather than their bytes, so a tile that encodes differently
  * but looks the same is left alone, and the repository only changes when the map does. Tiles
  * the render no longer has are deleted. The index, the places and the game maps are replaced,
  * which changes nothing when they're the same. Each game map's own tiles, in
  * [[GameMaps.directory]], are published the same way, with their own index.
  */
object Publisher {
  /** What publishing a render changes.
    *
    * @param added the world's tiles that the render adds. Like `changed` and `removed`, these are
    *              only the world's: a game map's tiles, the surface's included, are in `maps`.
    * @param changed the world's tiles whose pixels the render changes
    * @param removed the world's tiles that the render no longer has
    * @param before how many of the world's tiles were published before
    * @param after how many of the world's tiles the render has
    * @param places the places that the render adds and removes
    * @param maps the game maps' own tiles, by map, for the maps with any changes
    * @param mapsFileChanged whether the game maps' file changed
    */
  final case class Changes(
    added: List[TileKey],
    changed: List[TileKey],
    removed: List[TileKey],
    before: Int,
    after: Int,
    places: PlaceChanges,
    maps: List[MapChanges] = List.empty,
    mapsFileChanged: Boolean = false
  ) {
    def isEmpty: Boolean =
      added.isEmpty && changed.isEmpty && removed.isEmpty && places.added.isEmpty && places.removed.isEmpty &&
        maps.isEmpty && !mapsFileChanged

    /** Whether the render lost a large part of the map, the sign of a library that can't read
      * all of a new cache */
    def shrank: Boolean =
      after < before * (1 - maxShrinkage)
  }

  final case class PlaceChanges(added: List[Place], removed: List[Place])

  /** What publishing a render changes in one game map's own tiles */
  final case class MapChanges(map: Int, added: List[TileKey], changed: List[TileKey], removed: List[TileKey]) {
    def isEmpty: Boolean =
      added.isEmpty && changed.isEmpty && removed.isEmpty
  }

  /** How much smaller than the published map a render may be before the report warns about it */
  val maxShrinkage = 0.05

  given Ordering[TileKey] = Ordering.by(tile => (tile.plane, -tile.zoom, tile.x, tile.y))

  def compare(render: Path, output: Path): Changes = {
    val world = compareTiles(render, output)
    val (placesBefore, placesAfter) = (readPlaces(output), readPlaces(render))
    val maps =
      (mapIDs(render) ++ mapIDs(output)).toList.sorted.map { id =>
        val directory = GameMaps.directory(id)
        val tiles = compareTiles(render.resolve(directory), output.resolve(directory))
        MapChanges(id, tiles.added, tiles.changed, tiles.removed)
      }.filterNot(_.isEmpty)
    world.copy(
      places = PlaceChanges(
        added = placesAfter.filterNot(placesBefore.toSet),
        removed = placesBefore.filterNot(placesAfter.toSet)
      ),
      maps = maps,
      mapsFileChanged = !sameBytes(render.resolve(GameMaps.fileName), output.resolve(GameMaps.fileName))
    )
  }

  /** The tiles under one root, the world's or a game map's */
  private def compareTiles(render: Path, output: Path): Changes = {
    val rendered = TileIndexFile.read(render).toSet
    val published = TileIndexFile.read(output).toSet
    val changed = (rendered & published).filterNot(tile => samePixels(render.resolve(tile.path), output.resolve(tile.path)))
    Changes(
      added = (rendered -- published).toList.sorted,
      changed = changed.toList.sorted,
      removed = (published -- rendered).toList.sorted,
      before = published.size,
      after = rendered.size,
      PlaceChanges(List.empty, List.empty)
    )
  }

  def publish(render: Path, output: Path, changes: Changes): Unit = {
    publishTiles(render, output, changes.added ++ changes.changed, changes.removed)
    List(TileIndex.fileName, Place.fileName).foreach(name => replace(render.resolve(name), output.resolve(name)))
    if (Files.exists(render.resolve(GameMaps.fileName))) replace(render.resolve(GameMaps.fileName), output.resolve(GameMaps.fileName))
    changes.maps.foreach { map =>
      val directory = GameMaps.directory(map.map)
      publishTiles(render.resolve(directory), output.resolve(directory), map.added ++ map.changed, map.removed)
    }
    // Every map's index, not only those of the maps with changes. If a publish stops between a map's
    // tiles and its index, the next finds no tiles to change there, but the index is still out of date.
    (mapIDs(render) ++ mapIDs(output)).foreach { id =>
      val directory = GameMaps.directory(id)
      publishMapIndex(render.resolve(directory), output.resolve(directory))
    }
  }

  private def publishMapIndex(render: Path, output: Path): Unit = {
    val index = render.resolve(TileIndex.fileName)
    if (Files.exists(index)) replace(index, output.resolve(TileIndex.fileName))
    // A map that's gone has no index, and its directory goes with it
    else {
      Files.deleteIfExists(output.resolve(TileIndex.fileName))
      if (Files.isDirectory(output)) deleteEmptyDirectories(output)
    }
  }

  private def publishTiles(render: Path, output: Path, replaced: List[TileKey], removed: List[TileKey]): Unit = {
    replaced.foreach(tile => replace(render.resolve(tile.path), output.resolve(tile.path)))
    removed.foreach(tile => Files.delete(output.resolve(tile.path)))
    removed.map(tile => output.resolve(tile.plane.toString)).distinct.foreach(deleteEmptyDirectories)
  }

  /** The game maps with tiles of their own in a directory, elsewhere included */
  private def mapIDs(directory: Path): Set[Int] = {
    val maps = directory.resolve(GameMaps.directory(0)).getParent
    val numbered =
      if (!Files.isDirectory(maps)) Set.empty
      else Using.resource(Files.list(maps))(_.iterator().asScala.toList).filter(Files.isDirectory(_)).flatMap(_.getFileName.toString.toIntOption).toSet
    numbered ++ Option.when(Files.isDirectory(directory.resolve(GameMaps.directory(GameMaps.elsewhere))))(GameMaps.elsewhere)
  }

  /** Whether two files hold the same bytes, or are both missing */
  private def sameBytes(a: Path, b: Path): Boolean =
    (Files.exists(a), Files.exists(b)) match {
      case (true, true) => java.util.Arrays.equals(Files.readAllBytes(a), Files.readAllBytes(b))
      case (existsA, existsB) => existsA == existsB
    }

  private def samePixels(a: Path, b: Path): Boolean = {
    val (imageA, imageB) = (ImageIO.read(a.toFile), ImageIO.read(b.toFile))
    val (width, height) = (imageA.getWidth, imageA.getHeight)
    width == imageB.getWidth && height == imageB.getHeight &&
      java.util.Arrays.equals(
        imageA.getRGB(0, 0, width, height, null, 0, width),
        imageB.getRGB(0, 0, width, height, null, 0, width)
      )
  }

  /** The places in a directory, or none if it has no places file */
  private def readPlaces(directory: Path): List[Place] = {
    val file = directory.resolve(Place.fileName)
    if (!Files.exists(file)) List.empty
    else parser.decode[List[Place]](Files.readString(file)).fold(error => throw IllegalStateException(s"Couldn't read $file", error), identity)
  }

  private def replace(from: Path, to: Path): Unit = {
    Files.createDirectories(to.getParent)
    Files.move(from, to, StandardCopyOption.REPLACE_EXISTING): Unit
  }

  /** Deletes the directories under the root, and the root itself, that have nothing left in them */
  private def deleteEmptyDirectories(root: Path): Unit =
    Using.resource(Files.walk(root))(_.sorted(Comparator.reverseOrder()).iterator().asScala.toList)
      .filter(Files.isDirectory(_))
      .foreach(directory => if (Using.resource(Files.list(directory))(!_.findAny().isPresent)) Files.delete(directory))
}
