package com.leagueplans.uicommon.utils.laminar

import com.leagueplans.uicommon.wrappers.animation.Animation
import com.raquo.laminar.api.{Laminar, eventPropToProcessor}
import com.raquo.laminar.defs.eventProps.GlobalEventProps
import com.raquo.laminar.keys.EventProcessor
import org.scalajs.dom.*

object LaminarOps {
  extension (self: GlobalEventProps) {
    def onKey(key: String): EventProcessor[KeyboardEvent, KeyboardEvent] =
      self.onKeyDown.filter(_.key == key)
  }
  
  extension (self: Laminar) {
    def onMountAnimate[E <: self.Element](f: E => Animation.Instance): self.Modifier[E] =
      self.onMountUnmountCallbackWithState[E, Animation.Instance](
        mountContext => f(mountContext.thisNode),
        (_, maybeAnimation) => maybeAnimation.foreach(_.cancel())
      )
    
    def withResizeObserver[E <: self.Element](
      options: ResizeObserverOptions
    )(f: ResizeObserverEntry => Unit): self.Modifier[E] =
      self.onMountUnmountCallbackWithState[E, ResizeObserver](
        mount = ctx => {
          val observer = ResizeObserver((entries, _) => entries.headOption.foreach(f))
          observer.observe(ctx.thisNode.ref, options)
          observer
        },
        unmount = (ctx, maybeObserver) => 
          maybeObserver.foreach(_.unobserve(ctx.ref))
      )
  }
}
