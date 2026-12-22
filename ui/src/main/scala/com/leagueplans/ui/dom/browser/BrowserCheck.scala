package com.leagueplans.ui.dom.browser

import com.leagueplans.ui.storage.local.LocalStorage
import org.scalajs.dom.window

import scala.scalajs.js

/** Finds whether the planner will work well in this browser, before anything that might not is
  * started */
object BrowserCheck {
  enum Problem {
    /** The browser lacks something that the planner can't run without */
    case Unsupported
    /** The planner runs, but it's made for bigger screens */
    case Phone
  }

  final case class Device(hasTouchscreen: Boolean, hasMouse: Boolean, screenWidth: Double, screenHeight: Double)

  /** The problem to tell the user about, if there is one that they haven't dismissed */
  def apply(): Option[Problem] =
    check(
      supported = isSupported(js.Dynamic.global.globalThis),
      Device(
        hasTouchscreen = window.matchMedia("(any-pointer: coarse)").matches,
        hasMouse = window.matchMedia("(any-pointer: fine)").matches,
        screenWidth = window.screen.width,
        screenHeight = window.screen.height
      ),
      phoneDismissed = LocalStorage.get(phoneDismissedKey).nonEmpty
    )

  /** Doesn't tell the user again, in this browser, that the planner isn't made for phones */
  def dismissPhone(): Unit =
    LocalStorage.set(phoneDismissedKey, "true")

  private[browser] def check(supported: Boolean, device: Device, phoneDismissed: Boolean): Option[Problem] =
    if (!supported) Some(Problem.Unsupported)
    else if (isPhone(device) && !phoneDismissed) Some(Problem.Phone)
    else None

  /** Tablets have bigger screens than this, whichever way round they're held */
  private def isPhone(device: Device): Boolean =
    device.hasTouchscreen && !device.hasMouse && device.screenWidth.min(device.screenHeight) < 600

  /** What saving and loading plans can't do without, looked for by feature rather than by the
    * browser's name:
    *  - shared workers, which do the saving and loading
    *  - the origin private file system, which holds the plans, with a way to write files and to
    *    rename them
    *  - web locks, which keep tabs from overwriting each other's changes
    *
    * @param global the page's global object
    */
  private[browser] def isSupported(global: js.Any): Boolean =
    List(
      List("SharedWorker"),
      List("navigator", "storage", "getDirectory"),
      List("navigator", "locks", "request"),
      List("FileSystemFileHandle", "prototype", "createWritable"),
      List("FileSystemFileHandle", "prototype", "move")
    ).forall(path => js.typeOf(find(global, path)) == "function")

  private def find(from: js.Any, path: List[String]): js.Any =
    path.foldLeft(from)((parent, name) =>
      if (js.isUndefined(parent) || parent == null) js.undefined
      else parent.asInstanceOf[js.Dynamic].selectDynamic(name)
    )

  private val phoneDismissedKey = "phone-notice-dismissed"
}
