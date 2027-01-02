package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.dom.planning.map.PinnedMap
import com.leagueplans.ui.model.player.shop.{ShopPage, ShopSearch}
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var

object ShopNavigation {
  enum View {
    /** The front page, or the results if anything has been typed in the search box */
    case Home
    case OfKind(kind: String)
    case InRegion(region: String)
    case OfShop(page: Int)
    case SellersOf(item: Item.ID)
  }

  enum HomeTab {
    case InPlan, Kind, Location
  }

  /** A page that was opened, and how it was left, for going back to it */
  final class Visit(val view: View) {
    var scrolledTo: Double = 0
    /** How many of an item to compare its sellers for */
    val amount: Var[String] = Var("1")
    val cheapestFirst: Var[Boolean] = Var(true)
    val showAll: Var[Boolean] = Var(false)
    /** Whether its shops are on a map, rather than in a list */
    val showsMap: Var[Boolean] = Var(false)
    val mapPosition: Var[Option[PinnedMap.Position]] = Var(None)
    /** An item whose card opens with the page, and how many of the item it starts on */
    private[ShopNavigation] var card: Option[(Item.ID, Option[Int])] = None
  }

  /** Whether the text is a different search, rather than the same one being typed or corrected */
  private[shop] def isNewSearch(before: String, after: String): Boolean = {
    val (from, to) = (before.trim.toLowerCase, after.trim.toLowerCase)
    to.isEmpty || !(from.startsWith(to) || to.startsWith(from))
  }
}

/** Which of the section's pages is open, and what's been chosen on them. None of it depends on the
  * focused step, so all of it is kept when the focus changes. */
final class ShopNavigation {
  import ShopNavigation.*

  /** From the newest. The last is always the front page. */
  private val visits = Var(List(Visit(View.Home)))
  private val queryState = Var("")
  private val stockChoices = Var(Map.empty[Int, Shop.ID])
  private val locationChoices = Var(Map.empty[Int, Int])

  val current: Signal[Visit] = visits.signal.map(_.head).distinct
  val previous: Signal[Option[Visit]] = visits.signal.map(_.drop(1).headOption).distinct
  val query: Signal[String] = queryState.signal

  /** Whether maps of shops have the plan's other steps on them */
  val showSteps: Var[Boolean] = Var(false)
  val homeTab: Var[Option[HomeTab]] = Var(None)
  /** The results tab that was picked, if one was. Otherwise, the closest match decides. */
  val resultTab: Var[Option[ShopSearch.Tab]] = Var(None)

  def search(text: String): Unit = {
    val isNew = isNewSearch(queryState.now(), text)
    if (isNew) resultTab.set(None)
    val visit = Visit(View.Home)
    // Correcting a search while looking at the map keeps the map
    if (!isNew) visits.now().headOption.filter(_.view == View.Home).foreach(last => visit.showsMap.set(last.showsMap.now()))
    locationChoices.set(Map.empty)
    queryState.set(text)
    visits.set(List(visit))
  }

  def home(): Unit = search("")

  def open(view: View): Unit =
    visits.update(visits => if (visits.head.view == view) visits else Visit(view) :: visits)

  /** Opens a shop at an item, with the card for buying it open
    *
    * @param amount how many the card starts on, or None for the fewest
    */
  def openAt(page: Int, item: Item.ID, amount: Option[Int]): Unit = {
    val visit = Visit(View.OfShop(page))
    visit.card = Some((item, amount))
    visits.update(visits => visit :: visits)
  }

  /** Whether an item's card should open now, and how many it starts on. It only opens once, so that it
    * doesn't open again when the page is come back to. */
  def takeCard(item: Item.ID): Option[Option[Int]] = {
    val visit = visits.now().head
    val taken = visit.card.collect { case (`item`, amount) => amount }
    if (taken.nonEmpty) visit.card = None
    taken
  }

  /** Compares an item's sellers for an amount */
  def openSellers(item: Item.ID, amount: Int): Unit = {
    val visit = Visit(View.SellersOf(item))
    visit.amount.set(amount.toString)
    // Another section can ask for the page that's already open
    visits.update(visits => visit :: visits.dropWhile(_.view == visit.view))
  }

  def back(): Unit =
    visits.update(visits => if (visits.sizeIs > 1) visits.tail else visits)

  /** The stock table to show for a shop, if one has been picked or it has a usual one */
  def stockOf(page: ShopPage): Signal[Option[Shop]] =
    stockChoices.signal.map(choices =>
      choices.get(page.id).flatMap(id => page.tables.find(_.id == id)).orElse(page.usual)
    ).distinct

  /** Picks a stock table that sells an item, if the shop has usual stock that doesn't. A shop with no
    * usual stock is left for the player to choose, as that depends on their progress. */
  def chooseStockWith(page: ShopPage, sells: Shop => Boolean): Unit = {
    val showing = stockChoices.now().get(page.id).flatMap(id => page.tables.find(_.id == id)).orElse(page.usual)
    if (showing.exists(!sells(_))) page.tables.find(sells).foreach(table => chooseStock(page, table.id))
  }

  def chooseStock(page: ShopPage, table: Shop.ID): Unit =
    stockChoices.update(_.updated(page.id, table))

  /** Which of a shop's locations to show, by its index. It starts on the one that was searched for, and
    * is always somewhere that has the stock being shown. */
  def locationOf(page: ShopPage): Signal[Int] =
    Signal.combine(locationChoices.signal, queryState.signal, stockOf(page)).map { (choices, query, stock) =>
      val available = page.locationsOf(stock)
      choices.get(page.id).filter(index => available.exists(_._2 == index)).getOrElse(
        available
          .flatMap((location, index) => ShopSearch.matching(location.name, query).map(_ -> index))
          .minOption
          .map(_._2)
          .orElse(available.headOption.map(_._2))
          .getOrElse(0)
      )
    }.distinct

  /** Shows the stock at the location too, if that varies */
  def chooseLocation(page: ShopPage, index: Int): Unit = {
    locationChoices.update(_.updated(page.id, index))
    if (page.stockVariesByLocation)
      page.tables.find(_.locations.contains(page.locations(index))).foreach(table => chooseStock(page, table.id))
  }
}
