package com.leagueplans.scraper.wiki.decoder.places

import com.leagueplans.common.model.Place
import com.leagueplans.scraper.wiki.model.PageDescriptor
import com.leagueplans.scraper.wiki.parser.Term
import com.leagueplans.scraper.wiki.parser.Term.Template

/** The places a location, activity or shop page puts on the map: one for each point its infobox's
  * versions give a `{{Map}}` for. A page whose map is only a picture gives none, and is fixed on
  * the wiki rather than here.
  */
object WikiPlaceDecoder {
  private val infoboxes = Set("infobox location", "infobox activity", "infobox shop")

  /** A coordinate pair as `{{Map}}` takes them: "1245,3557", "1245:3557" or "x:1245,y:3557".
    * Coordinates have at least three digits, so a radius such as "r:4" isn't one. */
  private val coordinates = """(?:x:)?(\d{3,5})\s*[,:]\s*(?:y:)?(\d{3,5})""".r

  def decode(page: PageDescriptor.Name, terms: List[Term]): List[Place] =
    terms.collect { case template: Template if infoboxes.contains(template.name.trim.toLowerCase) => template }
      .flatMap(_.objects.toList)
      .flatMap(infobox =>
        infobox.namedParams.get("map").toList.flatMap(mapTemplate).flatMap(place(nameOf(page, infobox), _))
      )
      .distinct
      .sortBy(place => (place.x, place.y, place.plane))

  /** The infobox's name, or the page's without anything in brackets */
  private def nameOf(page: PageDescriptor.Name, infobox: Template.Object): String =
    infobox.namedParams.get("name").flatMap(plainText)
      .getOrElse(page.wikiName.replaceAll("""\s*\(.*\)$""", ""))

  private def mapTemplate(value: List[Term]): Option[Template] =
    value.collectFirst { case template: Template if template.name.trim.equalsIgnoreCase("map") => template }

  /** Where the map's centre is: its x and y if it gives them, else the middle of its points */
  private def place(name: String, map: Template): Option[Place] = {
    val named = map.objects.headOption.fold(Map.empty[String, List[Term]])(_.namedParams)
    def number(key: String): Option[Int] =
      named.get(key).flatMap(plainText).flatMap(_.toIntOption)

    val centre =
      number("x").zip(number("y")).orElse {
        val points = map.anonParams.flatMap(plainText).flatMap(coordinates.findAllMatchIn).map(m => (m.group(1).toInt, m.group(2).toInt))
        Option.when(points.nonEmpty)((
          (points.map(_._1).min + points.map(_._1).max) / 2,
          (points.map(_._2).min + points.map(_._2).max) / 2
        ))
      }
    centre.map((x, y) => Place(name, x, y, number("plane").getOrElse(0), kindOf(number("zoom"))))
  }

  /** How far in the page's own map is zoomed says how big the place is */
  private def kindOf(zoom: Option[Int]): Place.Kind =
    zoom match {
      case Some(zoom) if zoom < 1 => Place.Kind.Kingdom
      case Some(1) => Place.Kind.Town
      case _ => Place.Kind.Local
    }

  private def plainText(value: List[Term]): Option[String] =
    Option.when(value.forall(_.isInstanceOf[Term.Unstructured]))(
      value.collect { case Term.Unstructured(raw) => raw }.mkString.trim
    ).filter(_.nonEmpty)
}
