package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{AcceptedShops, ScrapedShop, Shop, ShopLine, ShopMode}

object ShopUpdate {
  /** A shop that the scrape didn't find, which stays as it was
    *
    * @param candidates new shops that it may have become
    */
  final case class Gone(shop: Shop, candidates: Vector[Shop])

  /** What happened to one thing that a shop sells
    *
    * @param before None if the shop has started to sell it
    * @param after what the scrape says, or None if the shop has stopped selling it
    */
  final case class LineChange(shop: Shop, before: Option[ShopLine], after: Option[ShopLine]) {
    /** Whether a price that was worked out from the item's value is now set by hand, or the reverse */
    def isDifferentKindOfPrice: Boolean =
      (before.map(_.pricing), after.map(_.pricing)) match {
        case (Some(_: Pricing.Rising), Some(_: Pricing.Fixed)) => true
        case (Some(_: Pricing.Fixed), Some(_: Pricing.Rising)) => true
        case _ => false
      }

    /** Whether something is no longer sold in an amount that it was. Plans save how many of an item are
      * bought, so those could no longer be bought exactly. The amounts are only read out of an item's
      * name on the wiki, so a mistake is likelier than a real change. */
    def losesBundle: Boolean =
      (before, after) match {
        case (Some(before), Some(after)) => (sizes(before.pricing) -- sizes(after.pricing)).nonEmpty
        case _ => false
      }

    private def sizes(pricing: Pricing): Set[Int] =
      pricing match {
        case Pricing.Fixed(offers) => offers.toList.map(_.size).toSet
        case _: Pricing.Rising => Set(1)
      }
  }

  /** A shop that changed in some way besides what it sells */
  final case class DetailsChange(before: Shop, after: Shop)

  /** Works out what accepting a scrape would change.
    *
    * A shop is known by its page and its label. The label's case and punctuation are ignored, as
    * editors sometimes change only those, such as from "Ring of charos" to "Ring of Charos".
    */
  def from(accepted: AcceptedShops, scraped: Vector[ScrapedShop]): ShopUpdate = {
    val existing = accepted.shops.map(shop => key(shop.pageID, shop.label) -> shop).toMap
    val (known, unknown) = scraped.partition(shop => existing.contains(key(shop.pageID, shop.label)))
    val found = known.map(shop => (existing(key(shop.pageID, shop.label)), shop)).sortBy((shop, _) => shop.id)

    val added =
      unknown
        .sortBy(shop => (shop.name, shop.pageID, shop.label))
        .zipWithIndex
        .map((shop, i) => shop.toShop(Shop.ID(accepted.nextID + i)))

    val foundIDs = found.map(_._1.id).toSet
    val missing = accepted.shops.filterNot(shop => foundIDs.contains(shop.id)).sortBy(_.id)
    val (held, changes) = found.flatMap(lineChanges).partition(_.losesBundle)

    ShopUpdate(
      AcceptedShops(
        accepted.nextID + added.size,
        (found.map((before, scraped) => keepBundles(before, scraped.toShop(before.id))) ++ missing ++ added).sortBy(_.id),
        accepted.retired
      ),
      added,
      missing.map(shop => Gone(shop, added.filter(isSimilar(shop, _)))),
      changes,
      held,
      found
        .map((before, scraped) => DetailsChange(before, scraped.toShop(before.id)))
        .filter(change => change.before.copy(lines = Vector.empty) != change.after.copy(lines = Vector.empty))
    )
  }

  private def key(pageID: Int, label: Option[String]): (Int, Option[String]) =
    (pageID, label.map(_.toLowerCase.filter(_.isLetterOrDigit)))

  /** Shops whose page was replaced keep their name, and those whose label was reworded keep their page */
  private def isSimilar(gone: Shop, added: Shop): Boolean =
    gone.pageID == added.pageID || gone.name.equalsIgnoreCase(added.name)

  private def lineChanges(before: Shop, after: ScrapedShop): Vector[LineChange] = {
    val old = byIdentity(before.lines)
    val updated = byIdentity(after.lines)
    val shop = after.toShop(before.id)

    (before.lines ++ after.lines)
      .map(identityOf)
      .distinct
      .map(line => LineChange(shop, old.get(line), updated.get(line)))
      .filter(change => change.before != change.after)
  }

  private def keepBundles(before: Shop, after: Shop): Shop = {
    val old = byIdentity(before.lines)
    after.copy(lines = after.lines.map(line =>
      old.get(identityOf(line)) match {
        case Some(previous) if LineChange(after, Some(previous), Some(line)).losesBundle =>
          line.copy(pricing = previous.pricing)
        case _ => line
      }
    ))
  }

  private def byIdentity(lines: Vector[ShopLine]): Map[LineIdentity, ShopLine] =
    lines.map(line => identityOf(line) -> line).toMap

  private type LineIdentity = (Int, Set[ShopMode])

  /** A shop sells an item once, but can do so on different terms in some game modes */
  private def identityOf(line: ShopLine): LineIdentity =
    (line.item, line.modes)
}

/** What accepting a scrape of the shops changes, as far as it can be without a person
  *
  * @param accepted the shops with the scrape accepted
  * @param added the shops that weren't there before, which were accepted
  * @param gone the shops that weren't found. They stay, as they may have been renamed.
  * @param changes what shops have started to sell, stopped selling, or changed the terms of. All of it
  *                was accepted.
  * @param held changes to the amounts that something is sold in, whose price stays as it was
  * @param details other changes to shops, which were accepted
  */
final case class ShopUpdate(
  accepted: AcceptedShops,
  added: Vector[Shop],
  gone: Vector[ShopUpdate.Gone],
  changes: Vector[ShopUpdate.LineChange],
  held: Vector[ShopUpdate.LineChange],
  details: Vector[ShopUpdate.DetailsChange]
)
