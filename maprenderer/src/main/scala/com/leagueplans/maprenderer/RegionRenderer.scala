package com.leagueplans.maprenderer

import net.runelite.cache.MapImageDumper
import net.runelite.cache.fs.Store
import net.runelite.cache.region.{Region, RegionLoader}
import net.runelite.cache.util.XteaKeyManager

import java.awt.image.BufferedImage
import java.io.IOException
import java.lang.reflect.Method
import scala.jdk.CollectionConverters.*

object RegionRenderer {
  // These are private in the library. If an upgrade renames one, this fails as soon as rendering starts.
  private val drawMapIcons: Method = {
    val method = classOf[MapImageDumper].getDeclaredMethod(
      "drawMapIcons", classOf[BufferedImage], classOf[Int], classOf[Int], classOf[Region], classOf[Int]
    )
    method.setAccessible(true)
    method
  }

  /** One past the highest region ID that the library loads */
  private val regionLimit: Int = {
    val field = classOf[RegionLoader].getDeclaredField("MAX_REGION")
    field.setAccessible(true)
    field.getInt(null)
  }

  /** Loads the regions that the library skipped, and so fails if any can't be read.
    *
    * When the library loads every region, it leaves out those whose data is corrupt, with nothing
    * to tell them apart from regions that don't exist. The map would be published with holes.
    */
  private[maprenderer] def loadSkipped(loader: RegionLoader): Unit = {
    val loaded = loader.getRegions.asScala.map(_.getRegionID).toSet
    (0 until regionLimit).filterNot(loaded).foreach { id =>
      // Null if the cache has no such region
      try loader.loadRegionFromArchive(id): Unit
      catch {
        case error: IOException =>
          throw IOException(s"Couldn't read region $id (${(id >> 8) * 64}, ${(id & 0xFF) * 64})", error)
      }
    }
  }
}

/** Draws game regions as images at 4 px per game tile, using RuneLite's map dumper.
  *
  * The game's map regions have needed no decryption keys since revision 237, so none are given.
  */
final class RegionRenderer(store: Store) {
  private val loader = RegionLoader(store, XteaKeyManager())
  /** Pixels per game tile */
  private val scale = 4
  /** Game tiles around a region on the image its icons are drawn on, more than half an icon's width */
  private val iconMargin = 8
  private val dumper = MapImageDumper(store, loader)
  dumper.setLabelRegions(false)
  dumper.setRenderLabels(false)
  dumper.setTransparency(true)
  dumper.load()
  RegionRenderer.loadSkipped(loader)

  def regions: List[Region] =
    loader.getRegions.asScala.toList

  /** Whether a tile is a bridge: its floor above is flagged to be walked on from the floor below.
    * The dumper draws such a tile's floor above on each floor's image, the floor itself one
    * image down.
    */
  def isBridge(x: Int, y: Int): Boolean =
    Option(loader.findRegionForWorldCoordinates(x, y)).exists(region =>
      (region.getTileSetting(1, x - region.getBaseX, y - region.getBaseY) & 2) != 0
    )

  /** Draws one plane of a region.
    *
    * The dumper draws the neighbouring regions' objects where they overlap this one, but only
    * this region's own icons, so an icon on a border would be cut in half. The icons, the
    * neighbours' included, are drawn here instead, at the same offsets the dumper uses for their
    * objects.
    *
    * They're drawn on a larger image first, with this region in its middle. The dumper draws an
    * icon that crosses an image's west or north edge from the wrong end of its sprite, so the
    * part of an icon on this region must never be at such an edge.
    */
  def render(region: Region, plane: Int): BufferedImage = {
    dumper.setRenderIcons(false)
    val image = Pixels.fixAlpha(dumper.drawRegion(region, plane))
    dumper.setRenderIcons(true)

    val icons = BufferedImage(image.getWidth + 2 * iconMargin * scale, image.getHeight + 2 * iconMargin * scale, BufferedImage.TYPE_INT_ARGB)
    for (dx <- -1 to 1; dy <- -1 to 1)
      Option(loader.findRegionForRegionCoordinates(region.getRegionX + dx, region.getRegionY + dy)).foreach(source =>
        RegionRenderer.drawMapIcons.invoke(
          dumper, icons, Int.box(iconMargin + 64 * dx), Int.box(iconMargin + 64 * -dy), source, Int.box(plane)
        )
      )
    val graphics = image.createGraphics()
    graphics.drawImage(icons.getSubimage(iconMargin * scale, iconMargin * scale, image.getWidth, image.getHeight), 0, 0, null)
    graphics.dispose()
    image
  }
}
