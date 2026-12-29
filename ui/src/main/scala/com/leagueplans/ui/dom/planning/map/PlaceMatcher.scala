package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import com.leagueplans.uicommon.facades.fusejs.FuseOptions
import com.leagueplans.uicommon.wrappers.fusejs.Fuse
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

import scala.scalajs.js

/** Finds places by name for "Jump to a place", forgiving typos as adding an item does, so
  * "lumbrige" finds Lumbridge. Matches are ranked by how closely the name matches and then by how
  * near its start the match is. A place's kind only breaks ties: kingdoms come before towns, towns
  * before named areas off the surface, and those before the smallest labels.
  *
  * Building the index is the expensive part, so build one matcher and reuse it.
  */
final class PlaceMatcher(places: Vector[Place]) {
  // Equally good matches come out in this order, so it's where the kind breaks ties
  private val ordered = places.sortBy(place => (PlaceMatcher.importance(place.kind), place.name))
  private val fuse =
    Fuse(ordered.map(place => PlaceMatcher.Entry(PlaceMatcher.normalise(place.name))).toList, PlaceMatcher.options)

  def apply(query: String, limit: Int): Vector[Place] = {
    val wanted = PlaceMatcher.normalise(query).take(PlaceMatcher.maxSearchLength)
    if (wanted.isEmpty) Vector.empty
    else fuse.searchIndices(wanted).iterator.take(limit).map(ordered).toVector
  }
}

object PlaceMatcher {
  private final case class Entry(name: String)

  private object Entry {
    given Codec[Entry] = deriveCodec
  }

  /** The same strictness as adding an item */
  private val options: FuseOptions =
    new FuseOptions {
      keys = js.defined(js.Array[FuseOptions.Key]("name"))
      threshold = js.defined(0.2)
      // Matches later in the name cost a little, rather than being ruled out
      distance = js.defined(1000)
    }

  /** Fuse searches every name again for each 32 characters it's given, so a long text pasted by
    * mistake would hold the page up. Few names are longer than this. */
  private val maxSearchLength = 32

  private def importance(kind: Place.Kind): Int =
    kind match {
      case Place.Kind.Kingdom => 0
      case Place.Kind.Town => 1
      case Place.Kind.Map => 2
      case Place.Kind.Local => 3
    }

  /** Lower case, with apostrophes dropped and runs of spaces and hyphens made single spaces, so
    * that "rimmingtons" finds "Rimmington's Mine" as closely as "rimmington's" does */
  private[map] def normalise(text: String): String =
    text.toLowerCase.replace("'", "").replaceAll("[\\s-]+", " ").trim
}
