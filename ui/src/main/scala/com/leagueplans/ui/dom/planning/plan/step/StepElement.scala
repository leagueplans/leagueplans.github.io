package com.leagueplans.ui.dom.planning.plan.step

import com.leagueplans.ui.dom.planning.drag.DragSession
import com.leagueplans.ui.dom.planning.forest.ForestUpdateConsumer.LazyNode
import com.leagueplans.ui.dom.planning.plan.step.drag.{PlanDropZone, StepDragSource, StepDraggingStatus}
import com.leagueplans.ui.dom.planning.plan.{CollapsedSteps, CompletedStep, FocusController, NewStepDraft, StepClipboard, StepHover}
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.common.model.Item
import com.leagueplans.ui.projection.client.{StepLoops, StepTimings}
import com.leagueplans.uicommon.dom.collapse.{HeightMask, InvertibleAnimationController}
import com.leagueplans.uicommon.dom.{ContextMenu, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handledAs
import com.leagueplans.uicommon.utils.laminar.HtmlElementOps.trackHeight
import com.leagueplans.uicommon.utils.laminar.LaminarOps.onKey
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, StringValueMapper, enrichSource, eventPropToProcessor, seqToModifier, textToTextNode}
import org.scalajs.dom.{EventTarget, HTMLElement, HTMLTextAreaElement, KeyValue, Node, document}

import scala.concurrent.duration.DurationInt
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object StepElement {
  def apply(
    stepID: Step.ID,
    step: Signal[Step],
    positionOffset: Signal[Int],
    substepsSignal: Signal[List[LazyNode[(L.HtmlElement, Signal[Int])]]],
    isFocused: Signal[Boolean],
    substepFocused: EventStream[Unit],
    focusOnCreation: Boolean,
    focusController: FocusController,
    collapsedSteps: CollapsedSteps,
    completionController: CompletedStep.Controller,
    draggingStatus: Var[StepDraggingStatus],
    hasErrorsSignal: Signal[Boolean],
    editingEnabledSignal: Signal[Boolean],
    timings: StepTimings,
    loops: StepLoops,
    items: Item.ID => Item,
    tooltip: Tooltip,
    contextMenu: ContextMenu,
    stepClipboard: StepClipboard,
    dragSession: DragSession,
    newStepDraft: NewStepDraft,
    stepHover: StepHover
  ): (L.Div, Signal[Int]) = {
    val isCompleted = completionController.signalFor(stepID)
    val isHovering = Var(false)
    val isDraggable = Var(false)
    val isDraggingSignal = draggingStatus.signal.map(_ != StepDraggingStatus.NotDragging).distinct
    val startOpen = !collapsedSteps.isCollapsed(stepID)
    // The substeps' elements are only built once they're to be shown, which can be never for the
    // many steps that stay collapsed. They stay built, and attached, once the step has opened. Opening
    // it again mustn't list them afresh, as that detaches them, and one that's about to take the focus
    // would miss it.
    val showSubsteps = Var(startOpen).distinct
    val animationController = InvertibleAnimationController(
      startOpen,
      animationDuration = 200.millis,
      beforeOpening = () => showSubsteps.set(true)
    )
    val hasSubsteps = substepsSignal.map(_.nonEmpty)
    val header = toHeader(
      stepID,
      step,
      hasSubsteps,
      isDraggingSignal,
      isFocused,
      isCompleted,
      hasErrorsSignal,
      isHovering.signal,
      isDraggable,
      animationController,
      timings,
      loops,
      items,
      positionOffset,
      tooltip,
      stepHover
    )
    val headerHeight = header.trackHeight()

    val element =
      L.div(
        L.cls(Styles.step),
        L.tabIndex(0),
        L.draggable <-- isDraggable,
        header,
        L.div(L.cls(Styles.substepsSidebar)),
        toSubsteps(substepsSignal, showSubsteps.signal, newStepDraft.rowIn(Some(stepID)), isDraggingSignal, animationController),
        toClickListeners(stepID, header, focusController),
        tooltip.register(
          L.span(L.cls(Styles.tooltip), "Click to focus or unfocus"),
          FloatingConfig.basicAnchoredTooltip(anchor = header, Placement.left, includeArrow = true)
        ),
        toFocusListeners(stepID, header, isFocused, focusOnCreation, focusController),
        substepFocused --> (_ => animationController.open()),
        // A new step being typed in among the substeps must be visible
        newStepDraft.shownIn.filter(_.contains(stepID)) --> (_ => animationController.open()),
        animationController.statusSignal.changes.collect {
          case InvertibleAnimationController.Status.Open => false
          case InvertibleAnimationController.Status.Closed => true
        } --> (collapsed => collapsedSteps.set(stepID, collapsed)),
        toHoverListeners(isHovering),
        isHovering.signal.changes --> (hovering =>
          if (hovering) stepHover.inPlan.set(Some(stepID)) else stepHover.leftRow(stepID)
        ),
        PlanDropZone.stepMarker(stepID),
        StepDragSource(
          stepID,
          hasSubsteps,
          draggingStatus.writer,
          header,
          closeSubsteps = animationController.close,
          dragSession,
          tooltip
        ),
        StepContextMenu(
          stepID,
          contextMenu,
          stepClipboard,
          completionController,
          editingEnabledSignal
        )
      )

    (element, toChildOffset(animationController, positionOffset, headerHeight))
  }

  @js.native @JSImport("/styles/planning/plan/step/step.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val step: String = js.native
    val substepsSidebar: String = js.native
    val headerWhileNotDragging: String = js.native
    val headerWhileDragging: String = js.native
    val substepsWhileNotDragging: String = js.native
    val substepsWhileDragging: String = js.native
    val substepList: String = js.native
    val substep: String = js.native
    val tooltip: String = js.native
  }

  private def toHeader(
    stepID: Step.ID,
    step: Signal[Step],
    hasSubsteps: Signal[Boolean],
    isDragging: Signal[Boolean],
    isFocused: Signal[Boolean],
    isCompleted: Signal[Boolean],
    hasErrors: Signal[Boolean],
    isHovering: Signal[Boolean],
    isDraggable: Var[Boolean],
    animationController: InvertibleAnimationController,
    timings: StepTimings,
    loops: StepLoops,
    items: Item.ID => Item,
    positionOffset: Signal[Int],
    tooltip: Tooltip,
    stepHover: StepHover
  ): L.Div =
    StepHeader(
      stepID,
      step,
      hasSubsteps,
      isFocused,
      isCompleted,
      hasErrors,
      isDraggable.writer,
      animationController,
      timings,
      loops,
      items,
      tooltip
    ).amend(
      // Only the header, so that a step's state isn't mistaken for its substeps'
      // Pointing at the step's marker on the map looks the same as pointing at the step
      L.cls <-- Signal.combine(
        isFocused,
        isCompleted,
        hasErrors,
        Signal.combine(isHovering, stepHover.onMap.signal.map(_.contains(stepID)).distinct).map(_ || _)
      ).map(StepBackground.from),
      PlanDropZone.headerMarker,
      L.cls <-- isDragging.splitBoolean(
        whenTrue = _ => Styles.headerWhileDragging,
        whenFalse = _ => Styles.headerWhileNotDragging
      ),
      L.top <-- positionOffset.map(offset => L.style.px(offset))
    )

  private def toSubsteps(
    substepsSignal: Signal[List[LazyNode[(L.HtmlElement, Signal[Int])]]],
    showSubsteps: Signal[Boolean],
    newStepRow: Signal[Option[(Int, L.Div)]],
    isDragging: Signal[Boolean],
    animationController: InvertibleAnimationController
  ): L.Div = {
    val substepItems = showSubsteps.flatMapSwitch {
      case true =>
        substepsSignal.split(identity)((child, _, _) => L.li(L.cls(Styles.substep), child.node._1))
      case false =>
        Signal.fromValue(List.empty[L.LI])
    }
    val list = L.ol(
      L.cls(Styles.substepList),
      L.children <-- Signal.combine(substepItems, newStepRow.map(_.map((index, row) => (index, L.li(row)))))
        .map(NewStepDraft.insertRow)
    )

    HeightMask(list, animationController).amend(
      L.cls <-- isDragging.splitBoolean(
        whenTrue = _ => Styles.substepsWhileDragging,
        whenFalse = _ => Styles.substepsWhileNotDragging
      )
    )
  }

  private def toFocusListeners(
    stepID: Step.ID,
    header: L.Div,
    isFocused: Signal[Boolean],
    focusOnCreation: Boolean,
    focusController: FocusController,
  ): L.Modifier[L.HtmlElement] = {
    var focusPending = focusOnCreation
    List(
      // A step built because the focus moved into it never sees that move as a change to
      // isFocused, so it takes the focus once it's mounted
      L.onMountCallback[L.HtmlElement] { ctx =>
        if (focusPending) {
          focusPending = false
          js.timers.setTimeout(0)(takeFocus(ctx.thisNode.ref, header.ref)): Unit
        }
      },
      L.onKey(KeyValue.Enter).handledAs(stepID) --> focusController.toggle,
      L.inContext[L.HtmlElement](ctx =>
        // Deferred until the DOM has settled, so that a step inside a collapsed superstep can
        // take focus once the superstep has started to open. Both directions are deferred to
        // keep them in order.
        isFocused.changes.delay(ms = 0) --> {
          case true => takeFocus(ctx.ref, header.ref)
          case false => ctx.ref.blur()
        }
      )
    )
  }

  /** Not from a text box, which the user may have opened, and be typing in, since the step was selected */
  private def takeFocus(step: HTMLElement, header: HTMLElement): Unit =
    document.activeElement match {
      case _: HTMLTextAreaElement => ()
      // It was clicked, so it's in view, and shouldn't move from under the pointer
      case `step` => ()
      case _ =>
        step.focus()
        KeepInView(step, header)
    }

  /** Selecting text by dragging from one step to another, or out of a new step's box, ends in a click
    * on whatever holds both ends, which is part of the step that they're in. So a click outside the
    * step's header only counts if the button was pressed in the same place. */
  private def toClickListeners(
    stepID: Step.ID,
    header: L.Div,
    focusController: FocusController
  ): L.Modifier[L.HtmlElement] = {
    var pressed = Option.empty[EventTarget]
    List(
      L.onMouseDown --> (event => pressed = Some(event.target)),
      L.onClick
        .filter(event => header.ref.contains(event.target.asInstanceOf[Node]) || pressed.contains(event.target))
        .handledAs(stepID) --> focusController.toggle
    )
  }

  private def toHoverListeners(isHovering: Var[Boolean]): L.Modifier[L.HtmlElement] =
    List(
      L.onMouseOver.handledAs(true) --> isHovering,
      L.inContext[L.HtmlElement](ctx =>
        L.onMouseOut.handledAs(
          document.activeElement == ctx.ref && document.hasFocus()
        ) --> isHovering
      ),
      L.onMouseOut.handledAs(false) --> isHovering,
      L.onFocus.handledAs(true) --> isHovering,
      L.onBlur.handledAs(false) --> isHovering
    )

  private def toChildOffset(
    animationController: InvertibleAnimationController,
    parentOffsetSignal: Signal[Int],
    headerHeightSignal: Signal[Int],
  ): Signal[Int] =
    Signal.combine(
      animationController.statusSignal,
      parentOffsetSignal,
      headerHeightSignal
    ).map {
      case (InvertibleAnimationController.Status.Open, offset, headerHeight) =>
        offset + headerHeight
      case _ =>
        0
    }
}
