package com.leagueplans.scraper.wiki.scraper

import com.leagueplans.common.model.Place
import com.leagueplans.scraper.maps.MapSheets
import com.leagueplans.scraper.wiki.decoder.places.WikiPlaceDecoder
import com.leagueplans.scraper.wiki.http.{WikiClient, WikiContentType, WikiSelector}
import com.leagueplans.scraper.wiki.model.PageDescriptor
import com.leagueplans.scraper.wiki.parser.TermParser
import com.leagueplans.scraper.wiki.streaming.*
import zio.Trace
import zio.stream.ZStream

/** The places on the wiki's location, activity and shop pages, for the map's search to fill the gaps in
  * the game's own place names */
final class WikiPlacesScraper(client: WikiClient, sheets: MapSheets) {
  private val infoboxes: List[PageDescriptor.Name.Template] =
    List("Infobox Location", "Infobox Activity", "Infobox Shop").map(PageDescriptor.Name.Template(_))

  def scrape(using Trace): PageStream[List[Place]] =
    ZStream
      .fromIterable(infoboxes)
      // One after the other, within the client's rate limit
      .flatMap(infobox => client.fetch(WikiSelector.PagesThatTransclude(infobox), WikiContentType.Revisions))
      .pageMapEither(TermParser.parse)
      .pageExtend
      .pageMap((page, terms) => WikiPlaceDecoder.decode(page.name, terms, sheets))
}
