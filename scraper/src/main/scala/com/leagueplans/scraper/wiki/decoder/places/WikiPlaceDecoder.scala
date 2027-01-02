package com.leagueplans.scraper.wiki.decoder.places

import com.leagueplans.common.model.Place
import com.leagueplans.scraper.maps.MapSheets
import com.leagueplans.scraper.wiki.model.{MapPin, PageDescriptor}
import com.leagueplans.scraper.wiki.parser.Term
import com.leagueplans.scraper.wiki.parser.Term.Template

/** The places a location, activity or shop page puts on the map: one for each point its infobox's
  * versions give a `{{Map}}` for. A page whose map is only a picture gives none, and is fixed on
  * the wiki rather than here. So does one that names a sheet with nothing at that point.
  */
object WikiPlaceDecoder {
  private val infoboxes = Set("infobox location", "infobox activity", "infobox shop")

  def decode(page: PageDescriptor.Name, terms: List[Term], sheets: MapSheets): List[Place] =
    terms.collect { case template: Template if infoboxes.contains(template.name.trim.toLowerCase) => template }
      .flatMap(_.objects.toList)
      .flatMap(infobox =>
        infobox.namedParams.get("map").flatMap(MapPinDecoder.decode).flatMap(sheets.toWorld).map(place(nameOf(page, infobox), _))
      )
      .distinct
      .sortBy(place => (place.x, place.y, place.plane))

  /** The infobox's name, or the page's without anything in brackets */
  private def nameOf(page: PageDescriptor.Name, infobox: Template.Object): String =
    infobox.namedParams.get("name").flatMap(MapPinDecoder.plainText)
      .getOrElse(page.wikiName.replaceAll("""\s*\(.*\)$""", ""))

  private def place(name: String, map: MapPin): Place =
    Place(name, map.x, map.y, map.plane, kindOf(map.zoom))

  /** How far in the page's own map is zoomed says how big the place is */
  private def kindOf(zoom: Option[Int]): Place.Kind =
    zoom match {
      case Some(zoom) if zoom < 1 => Place.Kind.Kingdom
      case Some(1) => Place.Kind.Town
      case _ => Place.Kind.Local
    }
}
