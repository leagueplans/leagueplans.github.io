package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.ui.dom.planning.player.item.DepositoryStacks.Layout
import com.leagueplans.ui.dom.planning.player.item.inventory.panel.{InventoryFooter, InventoryHeader}
import com.leagueplans.ui.dom.planning.player.item.{DepositoryStacks, StackElement}
import com.leagueplans.ui.dom.planning.section.SectionContext
import com.leagueplans.ui.model.player.item.{Depository, ItemStack}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, StringSeqValueMapper}

/** The inventory beside a shop, showing what there is to spend and the space left. Nothing in it can
  * be clicked: the Items section is for changing it. */
object ShopInventory {
  import ShopStyles.{DepositoryStyles, PanelStyles}

  def apply(ctx: SectionContext): L.Div = {
    val inventory = ctx.displayedPlayer.map(_.get(Depository.Kind.Inventory))
    val stacks = inventory.map(ctx.cache.stackRuns)
    val capacity = Signal.fromValue(Depository.Kind.Inventory.capacity)
    val toElement = (stack: ItemStack) =>
      StackElement(stack, ctx.tooltip, FloatingConfig.basicTooltip(Placement.bottom, offset = 6), hideTooltip = _ => Signal.fromValue(false))

    L.div(
      L.cls(DepositoryStyles.depository, PanelStyles.panel),
      InventoryHeader(),
      DepositoryStacks.within(stacks, capacity, Layout.Columns(4, rows = Some(7)), toElement),
      L.child.maybe <-- DepositoryStacks.beyond(stacks, capacity, renderLimit = 80, layout = Layout.Columns(4), toElement = toElement),
      InventoryFooter(inventory, ctx.cache, ctx.focusID, ctx.toasts, ctx.tooltip)
    )
  }
}
