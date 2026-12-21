package com.leagueplans.uicommon.utils.dom

import org.scalajs.dom.window

import scala.scalajs.js

/** The key that shortcuts like copy and undo use: Cmd on a Mac, iPhone or iPad, and Ctrl
  * elsewhere. For naming the key in text; the shortcuts themselves accept either.
  */
object CommandKey {
  lazy val name: String =
    if (isApple(platform)) "Cmd" else "Ctrl"

  /** Whether a platform name, as browsers report it, is one of Apple's */
  def isApple(platform: String): Boolean = {
    val lower = platform.toLowerCase
    List("mac", "iphone", "ipad", "ipod").exists(lower.startsWith)
  }

  /** `navigator.userAgentData.platform` where the browser has it ("macOS"), else the older
    * `navigator.platform` ("MacIntel") */
  private def platform: String = {
    val navigator = window.navigator.asInstanceOf[js.Dynamic]
    val modern = navigator.selectDynamic("userAgentData").asInstanceOf[js.UndefOr[js.Dynamic]]
      .toOption.flatMap(_.selectDynamic("platform").asInstanceOf[js.UndefOr[String]].toOption)
    modern.filter(_.nonEmpty).getOrElse(Option(window.navigator.platform).getOrElse(""))
  }
}
