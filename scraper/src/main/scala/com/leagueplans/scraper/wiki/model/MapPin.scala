package com.leagueplans.scraper.wiki.model

/** Where one of the wiki's maps is centred
  *
  * @param zoom how far in it's zoomed, if the page says
  * @param mapID which of the game's maps it shows, if the page says
  */
final case class MapPin(x: Int, y: Int, plane: Int, zoom: Option[Int], mapID: Option[Int])
