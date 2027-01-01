package com.leagueplans.scraper.dumper.shops

/** Which part of the world each place is in, for browsing shops */
private[shops] object Regions {
  /** The wiki's regions, which are those that leagues split the world into */
  private val known = List(
    "Asgarnia",
    "Desert",
    "Fremennik",
    "Kandarin",
    "Karamja",
    "Kourend",
    "Misthalin",
    "Morytania",
    "Tirannwn",
    "Varlamore",
    "Wilderness"
  )

  /** Places that the wiki gives no region, mostly as they're newer than the last league, or in none
    * of the leagues' regions */
  private val byPlace: Map[String, String] =
    List(
      "The sea" -> List(
        "The Pandemonium",
        "Coral Nurseries",
        "Anglers' Retreat",
        "Port Roberts",
        "The Summer Shore",
        "The Great Conch",
        "Deepfin Mine",
        "Deepfin Point",
        "Wyrmscraig",
        "Auchrie",
        "Shipyard"
      ),
      "Misthalin" -> List("Grand Exchange", "Lumbridge", "Varrock"),
      "Asgarnia" -> List("Port Sarim"),
      "Fremennik" -> List("Keldagrim"),
      "Kandarin" -> List("Yanille"),
      "Karamja" -> List("Shilo Village"),
      "Desert" -> List("Ruins of Unkah"),
      "Morytania" -> List("Darkmeyer", "Castle Drakan"),
      "Kourend" -> List("Shayzien Administration"),
      "Elsewhere" -> List("Zanaris", "Puro-Puro", "The Fractured Archive", "Death's Office"),
      "Wilderness" -> List("Last Man Standing")
    ).flatMap((region, places) => places.map(_ -> region)).toMap

  /** @param raw what the wiki gives as the region. Something that takes several regions to use
    *            lists them all, starting with the one it's in. */
  def of(place: String, raw: String): Option[String] =
    raw
      .split("[^A-Za-z]+")
      .flatMap(word => known.find(_.equalsIgnoreCase(word)))
      .headOption
      .orElse(byPlace.collectFirst { case (name, region) if place.contains(name) => region })
}
