package com.leagueplans.ui.dom.plans.actions

import com.leagueplans.ui.dom.QuotedName
import com.leagueplans.ui.model.HelpContact
import com.leagueplans.ui.storage.client.StorageClient
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.uicommon.dom.{IconButtonModifiers, ToastHub, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.EventStream
import com.raquo.airstream.state.StrictSignal
import com.raquo.laminar.api.L

import scala.concurrent.duration.DurationInt

/** Downloads the plan as a gzipped file, named after the plan as it is when the button is pressed. Any
  * damaged files are included as they are, as people share plans that won't open to get help, with a
  * warning so that nobody takes the download for a working backup. Which steps are done is left out. */
object DownloadButton {
  def apply(
    id: PlanID,
    name: StrictSignal[String],
    storage: StorageClient,
    toastPublisher: ToastHub.Publisher
  ): L.Button =
    AsyncButton("Download plan file", () => onClick(id, name.now(), storage, toastPublisher))

  /** A download icon, explained on hover, for a row in a list of plans
    *
    * @param name the plan's name when the button is pressed
    */
  def icon(
    id: PlanID,
    name: () => String,
    storage: StorageClient,
    toastPublisher: ToastHub.Publisher,
    tooltip: Tooltip
  ): L.Button =
    AsyncButton
      .withContent(FontAwesome.icon(FreeSolid.faDownload), () => onClick(id, name(), storage, toastPublisher))
      .amend(IconButtonModifiers("Download plan file", "Download plan file", tooltip, Placement.left))

  /** Each toast about downloading a plan replaces the last one about the same plan */
  private def toastKey(id: PlanID): String =
    s"download-$id"

  private def onClick(
    id: PlanID,
    name: String,
    storage: StorageClient,
    toastPublisher: ToastHub.Publisher
  ): EventStream[Unit] =
    storage.fetch(id, includeDamaged = true).changes.collectSome.flatMapSwitch {
      case Left(error) =>
        toastPublisher.publish(
          ToastHub.Type.Error,
          15.seconds,
          s"Couldn't download ${QuotedName(name)}",
          Some(error.message),
          key = Some(toastKey(id))
        )
        EventStream.fromValue(())

      case Right(plan) =>
        PlanDownload(name, plan.withoutCompletion).map(_ => if (plan.isDamaged) warnOfDamage(id, name, toastPublisher))
    }

  // A damaged step that was left behind, and isn't in the plan, doesn't stop the download being
  // imported, so this can't say for sure that it won't work
  private def warnOfDamage(id: PlanID, name: String, toastPublisher: ToastHub.Publisher): Unit =
    toastPublisher.publish(
      ToastHub.Type.Warning,
      15.seconds,
      s"${QuotedName(name)} was downloaded, but it's damaged",
      Some(s"Importing the file may not work, so don't rely on it as a backup. For help, send the file to ${HelpContact.description}."),
      key = Some(toastKey(id))
    )
}
