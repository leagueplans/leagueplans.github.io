package com.leagueplans.scraper.wiki.decoder.places

import com.leagueplans.scraper.wiki.model.MapPin
import com.leagueplans.scraper.wiki.parser.Term
import com.leagueplans.scraper.wiki.parser.Term.Template

/** Reads the `{{Map}}` that an infobox shows */
object MapPinDecoder {
  /** A coordinate pair as `{{Map}}` takes them: "1245,3557", "1245:3557" or "x:1245,y:3557".
    * Coordinates have at least three digits, so a radius such as "r:4" isn't one. */
  private val coordinates = """(?:x:)?(\d{3,5})\s*[,:]\s*(?:y:)?(\d{3,5})""".r

  /** Where the map's centre is: its x and y if it gives them, else the middle of its points
    *
    * @param value what the infobox has for its map, which can also be only a picture */
  def decode(value: List[Term]): Option[MapPin] =
    value.collectFirst { case template: Template if template.name.trim.equalsIgnoreCase("map") => template }.flatMap(pin)

  /** Where a row of a table of locations has someone. The row takes the same parameters as `{{Map}}`, with
    * a point for each spot they're found in. With several, it's the one nearest the middle, as they can be
    * too far apart for anyone to be there. */
  private[decoder] def spot(row: Template): Option[MapPin] =
    pin(row).map(centre =>
      points(row)
        .minByOption((x, y) => math.hypot(x - centre.x, y - centre.y))
        .fold(centre)((x, y) => centre.copy(x = x, y = y))
    )

  private def points(map: Template): List[(Int, Int)] =
    map.anonParams.flatMap(plainText).flatMap(coordinates.findAllMatchIn).map(m => (m.group(1).toInt, m.group(2).toInt))

  private def pin(map: Template): Option[MapPin] = {
    val named = map.objects.headOption.fold(Map.empty[String, List[Term]])(_.namedParams)
    def number(key: String): Option[Int] =
      named.get(key).flatMap(plainText).flatMap(_.toIntOption)

    val centre =
      number("x").zip(number("y")).orElse {
        val (xs, ys) = points(map).unzip
        Option.when(xs.nonEmpty)(((xs.min + xs.max) / 2, (ys.min + ys.max) / 2))
      }
    centre.map((x, y) => MapPin(x, y, number("plane").getOrElse(0), number("zoom"), number("mapID")))
  }

  private[decoder] def plainText(value: List[Term]): Option[String] =
    Option.when(value.forall(_.isInstanceOf[Term.Unstructured]))(
      value.collect { case Term.Unstructured(raw) => raw }.mkString.trim
    ).filter(_.nonEmpty)
}
