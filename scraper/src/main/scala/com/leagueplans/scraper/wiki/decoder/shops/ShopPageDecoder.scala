package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.decoder.places.MapPinDecoder
import com.leagueplans.scraper.wiki.model.{PageDescriptor, ShopPage}
import com.leagueplans.scraper.wiki.parser.Term
import com.leagueplans.scraper.wiki.parser.Term.{Link, Template}

object ShopPageDecoder {
  /** Some shops are on the page of whoever runs them, which has a person's infobox. The shop's own is
    * used if the page has both. */
  def decode(terms: List[Term]): ShopPage = {
    val infoboxes =
      infoboxesIn(terms).sortBy(template => !template.name.trim.equalsIgnoreCase("infobox shop"))

    ShopPage(
      infoboxes.flatMap(_.objectsInOrder).flatMap(_.namedParams.get("icon")).flatMap(icon).headOption,
      infoboxes
        .map(_.objectsInOrder.flatMap(pin))
        .find(_.nonEmpty)
        .getOrElse(Vector.empty)
    )
  }

  /** A page whose subject changes, such as after a quest, can have an infobox for each form it takes,
    * inside a switch between them */
  private def infoboxesIn(terms: List[Term]): List[Template] =
    terms.collect { case template: Template => template }.flatMap { template =>
      template.name.trim.toLowerCase match {
        case "switch infobox" =>
          template.objectsInOrder.toList.flatMap(_.namedParams.get("item")).flatMap(infoboxesIn)
        case name if name.startsWith("infobox ") => List(template)
        case _ => List.empty
      }
    }

  private def pin(version: Template.Object): Option[ShopPage.Pin] =
    version.namedParams.get("map").flatMap(MapPinDecoder.decode).map(
      ShopPage.Pin(_, version.namedParams.get("shopversion").flatMap(MapPinDecoder.plainText))
    )

  private def icon(value: List[Term]): Option[String] =
    value.collectFirst { case Link(PageDescriptor.Name.File(name, _), _) =>
      name.replace('_', ' ').replaceAll("(?i) (map )?icon$", "").trim
    }
}
