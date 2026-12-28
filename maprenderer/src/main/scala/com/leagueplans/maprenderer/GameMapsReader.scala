package com.leagueplans.maprenderer

import com.leagueplans.common.model.GameMap.{Link, Piece, Point}
import com.leagueplans.common.model.{GameMap, GameMapLocator, GameMaps}
import io.circe.syntax.*
import net.runelite.cache.definitions.loaders.{WorldMapDataLoader, WorldMapLoader}
import net.runelite.cache.definitions.{AbstractWorldMapDataDefinition, MapSquareDefinition, WorldMapDefinition, ZoneDefinition}
import net.runelite.cache.fs.Store
import net.runelite.cache.io.InputStream
import net.runelite.cache.region.Position
import net.runelite.cache.{IndexType, WorldMapManager}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** Reads the game's own world maps from the cache, and writes them as [[GameMaps.fileName]]: how
  * each map is put together from pieces of the world, and the entrances the game links between
  * maps.
  */
object GameMapsReader {
  /** A map's pieces, in the order the cache lists them */
  private[maprenderer] final case class Composite(squares: List[MapSquareDefinition], zones: List[ZoneDefinition])

  def read(store: Store): GameMaps = {
    val definitions =
      files(store, WorldMapManager.DETAILS_ID).map((id, bytes) => id -> WorldMapLoader().load(bytes, id)).toMap

    val unplaced =
      composites(store).sortBy(_._1).flatMap((id, composite) =>
        definitions.get(id).map(definition => map(id, definition, composite))
      )
    val locator = GameMapLocator(unplaced)
    val maps = unplaced.map(map => map.copy(start = start(map, definitions(map.id).position, locator)))

    val worldMap = WorldMapManager(store)
    worldMap.load()
    GameMaps(maps, links(worldMap.getIntermapLinks.asScala.toList, maps, locator))
  }

  def write(store: Store, out: Path): GameMaps = {
    val maps = read(store)
    Files.writeString(out.resolve(GameMaps.fileName), maps.asJson.noSpaces)
    maps
  }

  /** Every map's pieces in the order the cache lists them, which the game's own map data follows */
  def pieces(store: Store): List[GameMapGeography.Listed] =
    composites(store).flatMap((id, composite) =>
      composite.squares.map(square => GameMapGeography.Listed(id, piece(square), square = true)) ++
        composite.zones.map(zone => GameMapGeography.Listed(id, piece(zone), square = false))
    )

  private def composites(store: Store): List[(Int, Composite)] = {
    // The revision from which pieces no longer name a file of their own, as RuneLite's
    // WorldMapCompositeLoader has it
    val loader = WorldMapDataLoader(store.getIndex(IndexType.WORLDMAP).getRevision > 425)
    files(store, WorldMapManager.COMPOSITEMAP_ID).map((id, bytes) => id -> composite(bytes, loader))
  }

  /** A map's pieces, read as RuneLite's WorldMapCompositeLoader reads them but kept in order: it
    * puts them in hash sets, which lose the order that the game's own map data follows. The map's
    * icons, which come after, aren't needed. */
  private[maprenderer] def composite(bytes: Array[Byte], loader: WorldMapDataLoader): Composite = {
    val in = InputStream(bytes)
    val squares = List.fill(in.readUnsignedShort())(loader.loadMapSquare(in))
    val zones = List.fill(in.readUnsignedShort())(loader.loadZone(in))
    Composite(squares, zones)
  }

  private def files(store: Store, archiveID: Int): List[(Int, Array[Byte])] = {
    val archive = store.getIndex(IndexType.WORLDMAP).getArchive(archiveID)
    archive.getFiles(store.getStorage.loadArchive(archive)).getFiles.asScala.toList.map(file => file.getFileId -> file.getContents)
  }

  private def map(id: Int, definition: WorldMapDefinition, composite: Composite): GameMap =
    GameMap(
      id,
      Places.clean(definition.getName),
      definition.isSurface,
      start = Point(id, 0, 0, 0),
      squares = composite.squares.map(piece).sortBy(order),
      zones = composite.zones.map(piece).sortBy(order)
    )

  /** In the order they're shown, so that the published file only changes when the map does */
  private def order(piece: Piece): (Int, Int, Int) =
    (piece.displayX, piece.displayY, piece.minLevel)

  private[maprenderer] def piece(definition: AbstractWorldMapDataDefinition): Piece =
    definition match {
      case zone: ZoneDefinition =>
        Piece(
          64 * zone.sourceSquareX + 8 * zone.sourceZoneX,
          64 * zone.sourceSquareZ + 8 * zone.sourceZoneZ,
          zone.minLevel,
          zone.levels,
          64 * zone.displaySquareX + 8 * zone.displayZoneX,
          64 * zone.displaySquareZ + 8 * zone.displayZoneZ
        )
      case square =>
        Piece(
          64 * square.sourceSquareX,
          64 * square.sourceSquareZ,
          square.minLevel,
          square.levels,
          64 * square.displaySquareX,
          64 * square.displaySquareZ
        )
    }

  /** Where the game opens the map, which it gives as a point in the world. Failing that, the
    * middle of what the map shows. */
  private[maprenderer] def start(map: GameMap, position: Position, locator: GameMapLocator): Point =
    Option(position)
      .flatMap(position => locator.locate(position.getX, position.getY, position.getZ))
      .filter(_.map == map.id)
      .getOrElse {
        val pieces = map.squares ++ map.zones
        if (pieces.isEmpty) map.start
        else Point(map.id, pieces.map(_.displayX).sum / pieces.size, pieces.map(_.displayY).sum / pieces.size, 0)
      }

  /** The game's links that lead from one map to another */
  private[maprenderer] def links(all: List[(Position, Position)], maps: List[GameMap], locator: GameMapLocator): List[Link] =
    all
      .flatMap((from, to) => resolve(from, maps, locator).zip(resolve(to, maps, locator)).map(Link(_, _)))
      .filter(link => link.from.map != link.to.map)
      .sortBy(link => (link.from.map, link.from.x, link.from.y, link.from.plane))

  /** A link's end, which the game mostly gives as a point in the world, and otherwise as a point on
    * a map other than the surface */
  private def resolve(position: Position, maps: List[GameMap], locator: GameMapLocator): Option[Point] =
    locator.locate(position.getX, position.getY, position.getZ).orElse(
      maps.iterator
        .filterNot(_.surface)
        .map(map => Point(map.id, position.getX, position.getY, position.getZ))
        .find(locator.unlocate(_).nonEmpty)
    )
}
