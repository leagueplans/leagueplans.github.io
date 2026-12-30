package com.leagueplans.ui.dom.plans.actions

import com.leagueplans.ui.dom.QuotedName
import com.leagueplans.ui.dom.plans.PlanDialog.Styles
import com.leagueplans.ui.dom.plans.{PlanDialog, PlanManager, PlanName}
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.uicommon.dom.{Button, IconButtonModifiers, Modal, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.raquo.airstream.core.Observer
import com.raquo.airstream.state.{StrictSignal, Var}
import com.raquo.laminar.api.{L, eventPropToProcessor, textToTextNode}

/** Opens a dialog to delete a plan, which only goes ahead once the plan's name has been typed. Plans
  * can't be recovered, and a double click shouldn't be enough to lose one.
  */
object DeleteButton {
  /** Says what deleting the plan means */
  def warning(name: String): String =
    s"“$name” will be deleted permanently. This can't be undone. Download it first if you want a backup."

  /** Deletes the open plan */
  def apply(name: StrictSignal[String], manager: PlanManager, modal: Modal): L.Button =
    Button(_.handled --> Observer[Unit] { _ =>
      val current = name.now()
      modal.show(toDialog(current, modal, () => manager.deleteOpenPlan(current)))
    }).amend(
      "Delete this plan…"
    )

  /** A bin icon, explained on hover, for a row in a list of plans, none of which is open
    *
    * @param name the plan's name when the button is pressed
    */
  def icon(id: PlanID, name: () => String, manager: PlanManager, modal: Modal, tooltip: Tooltip): L.Button =
    toIcon(tooltip) { () =>
      val current = name()
      modal.show(toDialog(current, modal, () => manager.delete(id, QuotedName(current))))
    }

  /** The same, for a plan whose name couldn't be read, so can't be asked for */
  def unreadableIcon(id: PlanID, manager: PlanManager, modal: Modal, tooltip: Tooltip): L.Button =
    toIcon(tooltip)(() =>
      modal.show(toUnreadableDialog(id, modal, () => manager.delete(id, "the unreadable plan")))
    )

  private def toIcon(tooltip: Tooltip)(open: () => Unit): L.Button =
    Button(_.handled --> Observer[Unit](_ => open())).amend(
      FontAwesome.icon(FreeSolid.faTrashCan),
      IconButtonModifiers("Delete plan…", "Delete plan…", tooltip, Placement.left)
    )

  private def toUnreadableDialog(id: PlanID, modal: Modal, delete: () => Unit): L.FormElement =
    PlanDialog("delete-plan-title", "Delete this unreadable plan?", modal)(
      PlanDialog.body(
        L.p(
          L.cls(Styles.error),
          s"The plan with the ID $id will be deleted permanently. This can't be undone."
        ),
        L.p(
          L.cls(Styles.note),
          "A newer version of the site, or someone helping you, might still be able to read the plan. To keep that" +
            " chance, download the plan's file first."
        )
      ),
      PlanDialog.footer(
        "The plan is deleted from this browser.",
        PlanDialog.cancelButton(modal),
        PlanDialog.submitButton("Delete plan", danger = true)
      ),
      L.onSubmit.preventDefault --> Observer[Any] { _ =>
        modal.close()
        delete()
      }
    )

  private def toDialog(name: String, modal: Modal, delete: () => Unit): L.FormElement = {
    val typed = Var("")
    val matches = typed.signal.map(PlanName.matches(_, name)).distinct

    PlanDialog("delete-plan-title", "Delete this plan?", modal)(
      PlanDialog.body(
        L.p(
          L.cls(Styles.error),
          warning(name)
        ),
        L.label(L.cls(Styles.label), L.forId("delete-plan-name"), "Type the plan's name to confirm"),
        L.input(
          L.cls(Styles.field),
          L.idAttr("delete-plan-name"),
          L.nameAttr("delete-plan-name"),
          L.`type`("text"),
          L.autoComplete("off"),
          L.placeholder(name),
          // The dialog focuses this as it opens, rather than its close button
          L.autoFocus(true),
          L.controlled(
            L.value <-- typed.signal,
            L.onInput.mapToValue --> typed.writer
          )
        )
      ),
      PlanDialog.footer(
        "The plan is deleted from this browser.",
        PlanDialog.cancelButton(modal),
        PlanDialog.submitButton("Delete plan", danger = true).amend(L.disabled <-- matches.map(!_))
      ),
      L.onSubmit.preventDefault --> Observer[Any] { _ =>
        if (PlanName.matches(typed.now(), name)) {
          modal.close()
          delete()
        }
      }
    )
  }
}
