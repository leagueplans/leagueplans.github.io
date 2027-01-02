package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.dom.planning.section.SectionContext
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.plan.{Effect, ItemQuantity}
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.item.{ItemActions, ItemRules}
import com.leagueplans.ui.model.player.shop.{PurchaseDraft, Purchases}
import com.leagueplans.uicommon.dom.Popover
import com.raquo.airstream.core.Signal
import org.scalajs.dom.Element

object ShopBuying {
  /** A purchase in the focused step
    *
    * @param index its position among the step's effects
    */
  final case class Bought(index: Int, purchase: BuyFromShop)

  /** Puts a purchase into a step's effects, in place of the one that it adds to. That can have changed
    * since the draft was started, such as in another tab, in which case it's added on its own. */
  private[shop] def add(effects: List[Effect], draft: PurchaseDraft, to: Option[Bought]): List[Effect] =
    to.filter(bought => effects.lift(bought.index).contains(bought.purchase)) match {
      case Some(bought) => effects.updated(bought.index, draft.effect)
      case None => effects :+ draft.copy(existing = None).effect
    }

  /** The player that one of a step's effects applies to, going by what the effects before it do to items
    *
    * @param before the player before the step
    */
  private[shop] def playerAt(index: Int, effects: List[Effect], before: Player, rules: ItemRules): Player =
    effects.take(index).foldLeft(before) {
      case (player, change: ItemRules.Change) => rules(player, change)
      case (player, _) => player
    }
}

/** Buys things in the focused step
  *
  * @param boundary the element that cards prefer to stay within, so that they don't cover the plan
  */
final class ShopBuying(ctx: SectionContext, val boundary: () => Option[Element]) {
  import ShopBuying.Bought

  val popover: Popover = ctx.popover
  /** What the next effect of the focused step applies to */
  val player: Signal[Player] = ctx.playerAtInsertion

  private val effects: Signal[List[Effect]] =
    Signal.combine(ctx.focusID, ctx.forester.signal).map((focusID, forest) =>
      focusID.flatMap(forest.nodes.get).toList.flatMap(_.directEffects.underlying)
    ).distinct

  private val inStep: Signal[List[Bought]] =
    effects.map(_.zipWithIndex.collect { case (buy: BuyFromShop, index) => Bought(index, buy) }).distinct

  /** The player that a draft's costs come from: at the purchase it adds to, or else after the step */
  def payer(to: Signal[Option[Bought]], purchases: Purchases): Signal[Player] =
    Signal.combine(to, effects, ctx.baseline, player).map {
      case (Some(bought), effects, Some(before), _) =>
        ShopBuying.playerAt(bought.index, effects, before, ItemRules(ctx.cache.items, purchases))
      case (_, _, _, player) => player
    }

  /** The focused step's purchases of an item from a stock table. There's usually one at most, but moving
    * or pasting a purchase can add another that's split up differently. */
  def bought(table: Shop.ID, item: Item.ID): Signal[List[Bought]] =
    inStep.map(_.filter(bought =>
      bought.purchase.item == item && ctx.cache.shops.get(bought.purchase.shop).exists(_.id == table)
    )).distinct

  /** Adds a purchase to the focused step, if there is one, and reports it */
  val add: Signal[Option[(PurchaseDraft, Option[Bought], Shop) => Unit]] =
    ctx.effectEditor.map(_.map(edit => (draft, to, shop) =>
      ctx.undoToasts.report(
        s"Bought ${ItemActions.describe(ctx.cache.items(draft.line.item), ItemQuantity.Exact(draft.amount))}",
        Some(s"From ${shop.name}"),
        duration = UndoToasts.brief
      )(edit(ShopBuying.add(_, draft, to)))
    ))
}
