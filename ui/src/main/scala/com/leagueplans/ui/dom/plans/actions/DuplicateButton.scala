package com.leagueplans.ui.dom.plans.actions

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.dom.QuotedName
import com.leagueplans.ui.dom.plans.PlanManager
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.storage.ExportedPlanDecoder
import com.leagueplans.ui.storage.local.PlanLocalStorage
import com.leagueplans.ui.storage.migrations.MigrationError
import com.leagueplans.ui.storage.model.errors.{FileSystemError, StoredPlanError}
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.utils.airstream.EventStreamOps.andThen
import com.raquo.airstream.core.EventStream
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.StrictSignal
import com.raquo.laminar.api.L

import scala.concurrent.duration.DurationInt

/** Saves a copy of the plan, as it is when the button is pressed, and opens the copy */
object DuplicateButton {
  def apply(
    id: PlanID,
    name: StrictSignal[String],
    manager: PlanManager,
    toastPublisher: ToastHub.Publisher
  ): L.Button =
    AsyncButton("Make a copy", () => onClick(id, name.now(), manager, toastPublisher))

  /** Shared by the toasts about copying a plan, so that each replaces the last */
  private val toastKey = "copy-plan"

  /** The name a copy of the plan is given */
  def copyName(name: String): String =
    s"$name (copy)"

  private def onClick(
    id: PlanID,
    name: String,
    manager: PlanManager,
    toastPublisher: ToastHub.Publisher
  ): EventStream[Unit] =
    val movedOn = manager.movedOn()
    // Whether the copy was opened, once it's been saved
    var opened = false
    val leaveSaved = () => {
      opened = !movedOn()
      !opened
    }
    val exportPromise = manager.storage.fetch(id, includeDamaged = false).changes.collectSome
    exportPromise
      .andThen[DecodingFailure | MigrationError | FileSystemError, (PlanMetadata, Plan)](ExportedPlanDecoder.decode)
      .flatMapSwitch {
        case Right((_, plan)) =>
          val copy = copyName(name)
          report(id, name, manager.create(PlanMetadata(copy), plan.copy(name = copy), leaveSaved), () => opened, toastPublisher)

        case Left(error) =>
          fail(name, StoredPlanError.copying(error, id).message, toastPublisher)
          EventStream.fromValue(())
      }

  /** Opening the copy replaces the planning page, and with it anything listening from the page,
    * so this listens from outside it. It stops once the copy is saved.
    */
  private def report(
    originalID: PlanID,
    originalName: String,
    created: StrictSignal[Option[Either[FileSystemError, PlanID]]],
    wasOpened: () => Boolean,
    toastPublisher: ToastHub.Publisher
  ): EventStream[Unit] = {
    val owner = new ManualOwner
    created.foreach {
      case Some(Right(copyID)) =>
        // The copy opens as the original was left, such as on Settings and with the same steps
        // collapsed. The copy's page reads these when it opens, which is after this.
        PlanLocalStorage.copy(originalID, copyID)
        toastPublisher.publish(
          ToastHub.Type.Success,
          8.seconds,
          s"${if (wasOpened()) "Opened" else "Saved"} a copy of ${QuotedName(originalName)}",
          Some(if (wasOpened()) "You can rename the copy in Settings." else "The copy is in your list of plans."),
          key = Some(toastKey)
        )
        owner.killSubscriptions()

      case Some(Left(error)) =>
        fail(originalName, error.message, toastPublisher)
        owner.killSubscriptions()

      case None => ()
    }(using owner)
    created.changes.collectSome.mapToUnit
  }

  private def fail(name: String, reason: String, toastPublisher: ToastHub.Publisher): Unit =
    toastPublisher.publish(ToastHub.Type.Error, 15.seconds, s"Couldn't copy ${QuotedName(name)}", Some(reason), key = Some(toastKey))
}
