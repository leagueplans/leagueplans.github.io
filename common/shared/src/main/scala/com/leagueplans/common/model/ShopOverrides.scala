package com.leagueplans.common.model

import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}

object ShopOverrides {
  val empty: ShopOverrides = ShopOverrides(List.empty, List.empty)

  /** Every kind that a shop can have */
  val kinds: Set[String] =
    Set(
      "Archery",
      "Armour",
      "Clothes, silk, and fur",
      "Construction",
      "Crafting",
      "Farming",
      "Fishing",
      "Food and cooking",
      "General stores",
      "Herblore",
      "Hunter",
      "Magic",
      "Melee weapons",
      "Mining",
      "Pubs",
      "Rewards",
      "Skill capes",
      "Slayer",
      "Team capes",
      "Woodcutting"
    )

  /** The wiki's regions, which are those that leagues split the world into */
  val wikiRegions: List[String] =
    List(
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

  /** Every region that a shop can be in */
  val regions: Set[String] = wikiRegions.toSet + "The sea" + "Elsewhere"

  /** The title of the finding that lists overrides which change nothing */
  val unneeded: String =
    "Overrides that change nothing, as the wiki now agrees, or what they name isn't there. Correct or remove them."

  // Refuses fields that it doesn't know, as a misspelt one would otherwise do nothing
  private given Configuration = Configuration.default.withDefaults.withStrictDecoding

  /** The region of every shop at a place */
  final case class PlaceRegion(place: String, region: String, why: String)

  object PlaceRegion {
    given Codec[PlaceRegion] = ConfiguredCodec.derived
  }

  /** What to change about the shops on a page.
    *
    * @param table the label of the only stock table whose kinds to change, if it isn't all of them
    * @param items what to sell in place of each thing, by their names on the wiki. Each costs the same
    *              as what it replaces. An empty list leaves it out.
    */
  final case class OnPage(
    page: String,
    table: Option[String] = None,
    kinds: Option[List[String]] = None,
    items: Map[String, List[String]] = Map.empty,
    why: String
  )

  object OnPage {
    given Codec[OnPage] = ConfiguredCodec.derived
  }

  given Codec[ShopOverrides] = ConfiguredCodec.derived
}

/** Corrections to the shops that the wiki can't hold, which replace whatever was scraped. Each says why
  * it's needed.
  */
final case class ShopOverrides(regions: List[ShopOverrides.PlaceRegion], shops: List[ShopOverrides.OnPage]) {
  /** Mistakes that would otherwise reach players, or be ignored without a word */
  def problems: List[String] =
    List(
      regions.collect { case entry if !ShopOverrides.regions.contains(entry.region) =>
        s"${entry.place} has an unknown region: ${entry.region}"
      },
      shops.flatMap(shop =>
        shop.kinds.toList.flatten.filterNot(ShopOverrides.kinds.contains).map(kind => s"${shop.page} has an unknown kind: $kind")
      ),
      shops.collect { case shop if shop.table.nonEmpty && shop.items.nonEmpty =>
        s"${shop.page} names a table, which can only have kinds"
      },
      repeated(regions.map(_.place)),
      repeated(shops.map(shop => shop.page + shop.table.fold("")(table => s" ($table)"))),
      (regions.map(entry => entry.place -> entry.why) ++ shops.map(shop => shop.page -> shop.why)).collect {
        case (name, why) if why.isBlank => s"$name doesn't say why"
      }
    ).flatten

  private def repeated(names: List[String]): List[String] =
    names.diff(names.distinct).distinct.map(name => s"$name is listed more than once")
}
