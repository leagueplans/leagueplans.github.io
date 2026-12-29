package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.Item

object ShopSearch {
  enum Tab {
    case Items, Name, Location, Kind
  }

  /** @param items the items that match, closest first
    * @param shops for each way of matching a shop, the shops that do. A shop can match in several.
    * @param closest the tab with the closest match
    */
  final case class Results(items: Vector[Item], shops: Map[Tab, Vector[ShopPage]], closest: Tab) {
    def count(tab: Tab): Int =
      tab match {
        case Tab.Items => items.size
        case _ => shops.getOrElse(tab, Vector.empty).size
      }

    val isEmpty: Boolean = Tab.values.forall(count(_) == 0)
  }

  /** How closely text matches what was typed, from the closest */
  enum Match {
    /** All of it, or its plural */
    case Whole
    case WholeWord
    case WordStart
    /** Only from three letters, as fewer match too much */
    case InsideWord
  }

  given Ordering[Match] = Ordering.by(_.ordinal)

  private val wordCharacters = Set('\'', '’')
  private def inWord(char: Char): Boolean = char.isLetterOrDigit || wordCharacters(char)

  private def normalise(text: String): String =
    text.trim.toLowerCase.replace('’', '\'')

  def matching(text: String, query: String): Option[Match] =
    matchingAt(normalise(text), normalise(query)).map(_._1)

  /** @return the closest match, and where it is */
  private def matchingAt(text: String, query: String): Option[(Match, Int)] =
    if (query.isEmpty) None
    else if (text == query || text == s"${query}s") Some((Match.Whole, 0))
    else
      Iterator
        .iterate(text.indexOf(query))(from => text.indexOf(query, from + 1))
        .takeWhile(_ >= 0)
        .flatMap { from =>
          val end = from + query.length
          if (from > 0 && inWord(text(from - 1))) Option.when(query.length >= 3)((Match.InsideWord, from))
          else if (end < text.length && inWord(text(end))) Some((Match.WordStart, from))
          else Some((Match.WholeWord, from))
        }
        .minOption
}

/** Finds shops by their name, location, or kind, and the items that they sell */
final class ShopSearch(catalogue: ShopCatalogue, items: Item.ID => Item) {
  import ShopSearch.*

  private val sold = catalogue.items.toVector.map(items)

  def apply(query: String): Results = {
    val q = normalise(query)
    val foundItems =
      sold
        .flatMap(item => matchingAt(normalise(item.fullName), q).map((found, at) => (item, found, at)))
        // Where a name only contains what was typed, how far along makes no difference. The more shops
        // that sell an item, the likelier it's the one that's wanted.
        .sortBy((item, found, at) => (found, at > 0, -catalogue.shopsSelling(item.id), item.fullName))

    val foundShops = List[(Tab, ShopPage => Iterable[String])](
      Tab.Name -> (page => List(page.name)),
      Tab.Location -> (page => page.locations.map(_.name) ++ page.regions),
      Tab.Kind -> (_.kinds)
    ).map((tab, texts) =>
      // The pages are in order of their names, which sorting keeps for equal matches
      tab -> catalogue.pages.flatMap(page => closest(texts(page), q).map(page -> _)).sortBy(_._2)
    )

    // Ties go to the first
    val best = ((Tab.Items, foundItems.map(_._2)) :: foundShops.map((tab, found) => (tab, found.map(_._2))))
      .flatMap((tab, matches) => matches.minOption.map(tab -> _))
      .minByOption(_._2)
      .fold(Tab.Items)(_._1)

    Results(foundItems.map(_._1), foundShops.map((tab, found) => tab -> found.map(_._1)).toMap, best)
  }

  private def closest(texts: Iterable[String], query: String): Option[Match] =
    texts.flatMap(text => matchingAt(normalise(text), query).map(_._1)).minOption
}
