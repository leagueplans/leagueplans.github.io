package com.leagueplans.ui.dom.plans.actions

import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.HelpContact
import com.leagueplans.ui.storage.client.StorageClient
import com.leagueplans.ui.storage.model.{PlanExport, PlanID}
import com.leagueplans.uicommon.dom.{IconButtonModifiers, ToastHub, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.EventStream
import com.raquo.airstream.state.StrictSignal
import com.raquo.laminar.api.L
import org.scalajs.dom.*

import scala.concurrent.duration.DurationInt
import scala.scalajs.js.JSConverters.JSRichIterable
import scala.scalajs.js.typedarray.AB2TA

/** Downloads the plan as a gzipped file, named after the plan as it is when the button is pressed. Any
  * damaged files are included as they are, as people share plans that won't open to get help, with a
  * warning so that nobody takes the download for a working backup. */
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
          "Couldn't prepare download",
          Some(error.message)
        )
        EventStream.fromValue(())

      case Right(plan) =>
        compress(plan).map { data =>
          triggerDownload(name, data)
          if (plan.isDamaged) warnOfDamage(name, toastPublisher)
        }
    }

  // A damaged step that was left behind, and isn't in the plan, doesn't stop the download being
  // imported, so this can't say for sure that it won't work
  private def warnOfDamage(name: String, toastPublisher: ToastHub.Publisher): Unit =
    toastPublisher.publish(
      ToastHub.Type.Warning,
      20.seconds,
      s"“$name” was downloaded, but it's damaged",
      Some(s"Importing it may not work, so don't rely on it as a backup. For help, send it to ${HelpContact.description}.")
    )

  private def compress(plan: PlanExport): EventStream[Blob] = {
    val stream =
      new Blob(List(Encoder.encode(plan).getBytes.toTypedArray).toJSIterable)
        .stream()
        .pipeThrough(new CompressionStream(CompressionFormat.gzip))

    EventStream.fromJsPromise(new Response(stream).blob())
  }

  private def triggerDownload(name: String, data: Blob): Unit = {
    val url = URL.createObjectURL(data)
    L.a(L.href(url), L.download(s"$name.plan.gz")).ref.click()
    URL.revokeObjectURL(url)
  }
}
