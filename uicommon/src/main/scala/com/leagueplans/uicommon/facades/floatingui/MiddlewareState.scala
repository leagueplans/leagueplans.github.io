package com.leagueplans.uicommon.facades.floatingui

import scala.scalajs.js

// https://github.com/floating-ui/floating-ui/blob/d729054f1ebcf1d7c3e85c0967d455f816985671/packages/core/src/types.ts#L176
@js.native
trait MiddlewareState extends js.Object {
  def rects: ElementRects = js.native
}

// https://github.com/floating-ui/floating-ui/blob/d729054f1ebcf1d7c3e85c0967d455f816985671/packages/utils/src/index.ts#L18
@js.native
trait ElementRects extends js.Object {
  def reference: Rect = js.native
  def floating: Rect = js.native
}
