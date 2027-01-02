package com.leagueplans.ui.dom.plans.actions

import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.storage.model.{PlanExport, StepMappings}
import com.raquo.airstream.core.EventStream
import com.raquo.laminar.api.L
import org.scalajs.dom.{Blob, CompressionFormat, CompressionStream, Response, URL}

import scala.scalajs.js.JSConverters.JSRichIterable
import scala.scalajs.js.typedarray.AB2TA

/** Gives the browser a gzipped plan file to save */
object PlanDownload {
  /** Emits once the browser has the file */
  def apply(name: String, plan: PlanExport): EventStream[Unit] =
    compress(plan).map(save(name, _))

  /** The file for a plan as it is on the page, which may have changes that were never saved. It's the same as
    * if the plan were saved now, then downloaded, so it leaves out which steps are done. */
  def toExport(plan: Plan): PlanExport =
    PlanExport(
      Encoder.encode(PlanMetadata(plan.name)),
      Encoder.encode(plan.settings),
      Encoder.encode(StepMappings(plan.steps.toChildren, plan.steps.roots)),
      plan.steps.nodes.map((id, step) => id -> Encoder.encode(step.details))
    )

  private def compress(plan: PlanExport): EventStream[Blob] = {
    val stream =
      new Blob(List(Encoder.encode(plan).getBytes.toTypedArray).toJSIterable)
        .stream()
        .pipeThrough(new CompressionStream(CompressionFormat.gzip))

    EventStream.fromJsPromise(new Response(stream).blob())
  }

  private def save(name: String, data: Blob): Unit = {
    val url = URL.createObjectURL(data)
    L.a(L.href(url), L.download(s"$name.plan.gz")).ref.click()
    URL.revokeObjectURL(url)
  }
}
