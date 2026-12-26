package com.leagueplans.uicommon.dom

import com.raquo.laminar.api.{L, nodeSeqToModifier}
import com.raquo.laminar.codecs.StringAsIsCodec

/** An icon drawn as rounded lines, in the colour of the text around it. It stays smooth at small
  * sizes, where some of Font Awesome's filled icons look jagged on screens without high pixel
  * density. Screen readers skip it, so whatever it's on needs a name of its own.
  */
object StrokedIcon {
  /** @param strokeWidth how thick the lines are
    * @param paths the lines, drawn in a square of 16 by 16
    */
  def apply(strokeWidth: Double, paths: String*): L.SvgElement =
    L.svg.svg(
      L.svg.viewBox("0 0 16 16"),
      L.svg.fill("none"),
      L.svg.stroke("currentColor"),
      L.svg.strokeWidth(strokeWidth.toString),
      L.svg.strokeLineCap("round"),
      L.svg.strokeLineJoin("round"),
      L.svg.svgAttr("aria-hidden", StringAsIsCodec, namespace = None)("true"),
      paths.map(path => L.svg.path(L.svg.d(path)))
    )

  /** The cross on a dialog's close button */
  def close(): L.SvgElement =
    StrokedIcon(strokeWidth = 2, "M3 3l10 10M13 3L3 13").amend(L.svg.width("14"), L.svg.height("14"))
}
