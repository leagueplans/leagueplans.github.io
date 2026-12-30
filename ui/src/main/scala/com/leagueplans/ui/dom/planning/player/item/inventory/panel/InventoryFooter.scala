package com.leagueplans.ui.dom.planning.player.item.inventory.panel

import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.item.{BankTags, Depository, ItemStack}
import com.leagueplans.uicommon.dom.{Tooltip, ToastHub}
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, eventPropToProcessor, textToTextNode}
import org.scalajs.dom.window

import scala.concurrent.duration.DurationInt
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.util.{Failure, Success}

/** Beneath the inventory, as the bank has its footer: how many slots are taken, and a button that
  * copies the inventory as a RuneLite bank tag tab.
  */
object InventoryFooter {
  /** The most stacks a bank tag tab is given. It's far more than a player can carry, but a plan can
    * hold billions, which is too many to list. */
  private val maxTagged = 1000

  /** @param focusID the focused step, which the bank tag tab is named after */
  def apply(
    inventory: Signal[Depository],
    cache: Cache,
    focusID: Signal[Option[Step.ID]],
    toasts: ToastHub.Publisher,
    tooltip: Tooltip
  ): L.Div = {
    val slotsUsed = inventory.map(cache.slotsFilled)

    L.div(
      L.cls(Styles.footer),
      L.span(L.cls(Styles.label), "Slots"),
      L.span(
        L.cls(Styles.used),
        L.cls(Styles.over) <-- slotsUsed.map(_ > Depository.Kind.Inventory.capacity),
        L.text <-- slotsUsed.map(used => s"$used/${Depository.Kind.Inventory.capacity}")
      ),
      L.span(L.cls(Styles.spacer)),
      Card.withTooltip(
        L.button(
          L.cls(Styles.tags),
          L.tpe("button"),
          L.aria.label("Copy a RuneLite bank tag for the inventory"),
          FontAwesome.icon(FreeSolid.faTag),
          L.disabled <-- slotsUsed.map(_ == 0),
          L.onClick.compose(_.sample(inventory, focusID)) --> ((inventory, focusID) =>
            copyTags(cache.itemise(inventory, limit = maxTagged), BankTags.tabName(focusID), toasts)
          )
        ),
        slotsUsed.map(slotsUsed =>
          if (slotsUsed == 0) "The inventory is empty, so there's nothing to tag"
          else "Copy a RuneLite bank tag for the inventory"
        ),
        tooltip
      )
    )
  }

  /** Shared by the toasts about copying, so that each replaces the last */
  private val copyKey = "bank-tag"

  private def copyTags(stacks: List[ItemStack], tabName: String, toasts: ToastHub.Publisher): Unit = {
    import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global
    window.navigator.clipboard.writeText(BankTags.layout(tabName, stacks)).toFuture.onComplete {
      case Success(_) =>
        toasts.publish(
          ToastHub.Type.Success,
          15.seconds,
          s"Copied the inventory as the $tabName bank tag tab",
          Some("In the game's bank, right-click the + tab and choose Import tag tab. Importing needs RuneLite's Bank Tags plugin."),
          key = Some(copyKey)
        )
      case Failure(_) =>
        toasts.publish(
          ToastHub.Type.Error,
          15.seconds,
          "Couldn't copy to the clipboard",
          Some("The browser didn't allow copying. Try again after clicking on the page."),
          key = Some(copyKey)
        )
    }
  }

  @js.native @JSImport("/styles/planning/player/item/inventory/panel/inventoryFooter.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val footer: String = js.native
    val label: String = js.native
    val used: String = js.native
    val over: String = js.native
    val spacer: String = js.native
    val tags: String = js.native
  }
}
