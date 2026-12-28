package com.leagueplans.ui.wrappers.workers

import com.leagueplans.uicommon.facades.workers.{SharedWorker, SharedWorkerOptions, Worker}
import org.scalajs.dom.{URL, WorkerOptions, WorkerType}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://vite.dev/guide/features.html#import-with-constructors
object WorkerFactory {
  def storageCoordinator(): SharedWorker =
    new SharedWorker(
      new URL("/workers/storagecoordinator.js", js.`import`.meta.url.asInstanceOf[String]),
      new SharedWorkerOptions {
        name = "leagueplans-storage-coordinator"
        `type` = WorkerType.module
      }
    )

  /** Where the projection worker's script is. Vite only finds the scripts of workers whose address is
    * written where they're made, so [[projectionWorker]] can't use this. */
  @js.native @JSImport("/workers/projectionworker.js?worker&url", JSImport.Default)
  val projectionWorkerURL: String = js.native

  def projectionWorker(): Worker =
    new Worker(
      new URL("/workers/projectionworker.js", js.`import`.meta.url.asInstanceOf[String]),
      new WorkerOptions {
        name = "leagueplans-projection-worker"
        `type` = WorkerType.module
      }
    )
}
