package com.leagueplans.ui.dom.planning.player.item.card

import com.leagueplans.common.model.Item
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.dom.planning.player.item.ItemActionRunner
import com.leagueplans.ui.model.plan.Requirement
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.ItemActions.Holding
import com.leagueplans.ui.model.player.item.{ItemStack, ItemTransfer}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.uicommon.dom.{Popover, Tooltip}
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.state.StrictSignal
import com.raquo.laminar.api.{L, eventPropToProcessor, seqToModifier}
import org.scalajs.dom.{Element, KeyboardEvent}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Opens item cards from the stacks in the Items section.
  *
  * @param transferSettings the bank's quantity setting, which the bank's cards start on
  * @param boundary the element cards prefer to stay within, so that they don't cover the plan
  */
final class ItemCards(
  popover: Popover,
  runner: ItemActionRunner,
  requirementObserver: Signal[Option[Observer[Requirement]]],
  cache: Cache,
  transferSettings: StrictSignal[ItemTransfer.Settings],
  undoToasts: UndoToasts,
  tooltip: Tooltip,
  boundary: () => Option[Element]
) {
  /** Clicking the stack, or right-clicking it, opens its card. Clicking it again closes it. */
  def trigger(stack: ItemStack, place: Kind): L.Modifier[L.HtmlElement] = {
    val holding = Holding(stack.item, stack.noted, place)
    L.inContext(node =>
      List(
        L.tabIndex(0),
        L.role("button"),
        L.aria.label(ItemCards.label(stack)),
        L.cls(ItemCards.Styles.trigger),
        L.cls(ItemCards.Styles.selected) <-- popover.isAnchoredTo(node.ref),
        popover.closesWithAnchor,
        // Shift-clicks are left for quick moves
        L.onClick.filter(!_.shiftKey).compose(_.sample(popover.isAnchoredTo(node.ref))) --> (isOpen =>
          if (isOpen) popover.close() else open(holding, node.ref)
        ),
        L.onContextMenu.handled --> (_ => open(holding, node.ref)),
        L.onKeyDown.filter(isActivation).preventDefault --> (_ => open(holding, node.ref))
      )
    )
  }

  /** Whether a card is open on the element */
  def isOpenOn(element: Element): Signal[Boolean] =
    popover.isAnchoredTo(element)

  private val addDraft = AddItemCard.Draft()

  /** Where the card for adding an item is set to put it */
  val addsTo: Signal[Kind] =
    addDraft.target.signal

  /** For the bank search's results: clicking one opens a card that adds the item */
  def addTrigger(item: Item): L.Modifier[L.HtmlElement] =
    L.inContext(node =>
      List(
        L.cls(ItemCards.Styles.selected) <-- popover.isAnchoredTo(node.ref),
        popover.closesWithAnchor,
        L.onClick.compose(_.sample(popover.isAnchoredTo(node.ref))) --> (isOpen =>
          if (isOpen) popover.close()
          else popover.open(
            node.ref,
            AddItemCard(item, addDraft, runner, requirementObserver, undoToasts, tooltip, () => popover.close()),
            boundary(),
            below = true
          )
        )
      )
    )

  def open(holding: Holding, anchor: Element): Unit = {
    tooltip.close()
    popover.open(
      anchor,
      ItemCard(holding, ItemCards.initialAmount(holding, transferSettings.now().quantity), runner, requirementObserver, cache, undoToasts, tooltip, () => popover.close()),
      boundary()
    )
  }

  private def isActivation(event: KeyboardEvent): Boolean =
    event.key == "Enter" || event.key == " "
}

object ItemCards {
  /** What a screen reader says for a stack. It's read in place of the stack's own text, so it has to
    * say how many there are, and whether they're noted, which only the icon shows. */
  private[card] def label(stack: ItemStack): String = {
    val count = if (stack.quantity == 1) "" else s"${stack.quantity.withCommas} × "
    val noted = if (stack.noted) " (noted)" else ""
    s"$count${stack.item.fullName}$noted: open its card"
  }

  /** A bank stack's card starts on the bank's quantity setting. An inventory stack that's a single
    * item, as unnoted unstackable items are, starts on 1. Other cards start on the whole stack.
    *
    * @param bankQuantity the bank's quantity setting
    */
  private[card] def initialAmount(holding: Holding, bankQuantity: ItemTransfer.Quantity): String =
    holding.place match {
      case Kind.Bank =>
        bankQuantity match {
          case ItemTransfer.Quantity.One => "1"
          case ItemTransfer.Quantity.Five => "5"
          case ItemTransfer.Quantity.Ten => "10"
          case ItemTransfer.Quantity.X(amount) => amount.toString
          case ItemTransfer.Quantity.All => "Max"
        }
      case Kind.Inventory if !holding.noted && !holding.item.stackable => "1"
      case _ => "Max"
    }

  @js.native @JSImport("/styles/planning/player/item/card/itemCards.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val trigger: String = js.native
    val selected: String = js.native
  }
}
