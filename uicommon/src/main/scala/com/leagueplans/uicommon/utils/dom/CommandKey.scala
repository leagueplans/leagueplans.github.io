package com.leagueplans.uicommon.utils.dom

import org.scalajs.dom.window

import scala.scalajs.js

/** The names of the keys that shortcuts use, which differ on a Mac, iPhone or iPad. For naming the
  * keys in text; the shortcuts themselves don't depend on them.
  */
object CommandKey {
  /** The key for shortcuts like copy and undo, which accept either Cmd or Ctrl */
  lazy val name: String =
    nameOn(platform)

  /** The key that browsers report as Alt */
  lazy val altName: String =
    altNameOn(platform)

  private[dom] def nameOn(platform: String): String =
    if (isApple(platform)) "Cmd" else "Ctrl"

  private[dom] def altNameOn(platform: String): String =
    if (isApple(platform)) "Option" else "Alt"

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
