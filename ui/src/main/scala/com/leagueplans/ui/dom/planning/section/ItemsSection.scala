package com.leagueplans.ui.dom.planning.section

import com.leagueplans.ui.dom.planning.player.item.bank.{BankElement, BankFooter, BankSpaceCard}
import com.leagueplans.ui.dom.planning.player.item.card.{ItemCards, ShopsLink}
import com.leagueplans.ui.dom.planning.player.item.drag.ItemDrag
import com.leagueplans.ui.dom.planning.player.item.equipment.EquipmentElement
import com.leagueplans.ui.dom.planning.player.item.inventory.panel.InventoryPanel
import com.leagueplans.ui.dom.planning.player.item.{ItemActionRunner, ItemQuery}
import com.leagueplans.ui.model.player.item.ItemActions
import com.leagueplans.ui.model.player.shop.Purchases
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.L
import org.scalajs.dom.Element

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The bank sits on the left, taking the space that equipment and the inventory leave it on the
  * right at their in-game sizes. In a narrow section, they go beneath it instead. The bank is as
  * tall as its contents, from the inventory's height up to the view's, and then scrolls on its
  * own. In a narrow section, it's kept taller during a search, to leave room for the results.
  * Clicking any stack opens its card.
  *
  * Stacks can be dragged between the panels, and shift-clicked to move a whole stack.
  *
  * Drafts: the bank search and the bank's transfer settings don't depend on the focused step, so
  * they're kept when the focus changes. An open card does, so it closes.
  */
object ItemsSection {
  def apply(ctx: SectionContext): L.Div = {
    val bankQuery = Var("")
    var section = Option.empty[Element]
    val runner = ItemActionRunner(ctx.effectObserver, ctx.playerAtInsertion, ctx.undoToasts)

    val itemDrag =
      ItemDrag(
        ctx.dragSession,
        runner,
        ctx.isRecalculating,
        ctx.cache.items,
        ctx.tooltip,
        ctx.popover
      )

    val itemCards =
      ItemCards(
        ctx.popover,
        runner,
        ctx.requirementObserver,
        ctx.cache,
        itemDrag.settings.signal,
        ctx.undoToasts,
        ShopsLink(ctx.settings.map(Purchases(_, ctx.cache)).distinct, ctx.shopNavigation, ctx.openSection, ctx.tooltip),
        ctx.tooltip,
        // Cards prefer to stay over the section, so that the plan and step details stay visible
        boundary = () => section
      )

    val depositInventory = ItemActions.depositInventory(_, ctx.cache.items)

    // The outer element is the section's scroller, which scrolls when the view is too short for
    // the layout's minimum size
    L.div(
      L.cls(Styles.section),
      L.div(
        L.cls(Styles.layout),
        L.onMountUnmountCallback(ctx => section = Some(ctx.thisNode.ref), _ => section = None),
        BankElement(
          ctx.displayedPlayer,
          ctx.playerAtInsertion,
          bankQuery,
          ctx.cache,
          itemCards,
          itemDrag,
          ctx.tooltip,
          (slotsUsed, capacity) => BankFooter(
            slotsUsed,
            capacity,
            BankSpaceCard.trigger(ctx.popover, ctx.displayedPlayer, ctx.account, runner, ctx.tooltip, () => section),
            itemDrag.settings,
            runner,
            depositInventory,
            ItemActions.depositEquipment(_, ctx.cache.items),
            ctx.tooltip
          )
        ).amend(
          L.cls(Styles.bank),
          L.cls(Styles.searching) <-- bankQuery.signal.map(!ItemQuery.isEmpty(_))
        ),
        L.div(
          L.cls(Styles.worn),
          EquipmentElement(
            ctx.displayedPlayer,
            ctx.cache,
            itemCards,
            itemDrag,
            ctx.tooltip
          ).amend(L.cls(Styles.equipment)),
          InventoryPanel(
            ctx.displayedPlayer,
            bankQuery.signal,
            ctx.cache,
            itemCards,
            itemDrag,
            ctx.focusID,
            ctx.tooltip,
            ctx.toasts
          ).amend(L.cls(Styles.inventory))
        )
      )
    )
  }

  @js.native @JSImport("/styles/planning/section/itemsSection.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val section: String = js.native
    val layout: String = js.native
    val worn: String = js.native
    val equipment: String = js.native
    val inventory: String = js.native
    val bank: String = js.native
    val searching: String = js.native
  }
}
