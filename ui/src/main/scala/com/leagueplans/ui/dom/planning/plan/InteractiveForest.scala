package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.StepEditor
import com.leagueplans.ui.dom.planning.drag.DragSession
import com.leagueplans.ui.dom.planning.forest.{ForestUpdateConsumer, Forester}
import com.leagueplans.ui.dom.planning.plan.step.{KeepInView, StepElement}
import com.leagueplans.ui.dom.planning.plan.step.drag.{PlanDropZone, StepDraggingStatus, StepDropLocationIndicator}
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.model.player.FocusContext
import com.leagueplans.common.model.Item
import com.leagueplans.ui.projection.client.{StepLoops, StepTimings}
import com.leagueplans.uicommon.dom.{ContextMenu, Tooltip}
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource}
import com.raquo.laminar.nodes.ReactiveHtmlElement
import org.scalajs.dom.{HTMLElement, document}
import org.scalajs.dom.html.OList

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object InteractiveForest {
  def apply(
    forester: Forester[Step.ID, Step],
    focusContext: FocusContext,
    editingEnabled: Signal[Boolean],
    stepsWithErrorsSignal: Signal[Set[Step.ID]],
    timings: StepTimings,
    loops: StepLoops,
    items: Item.ID => Item,
    tooltip: Tooltip,
    contextMenu: ContextMenu,
    focusController: FocusController,
    collapsedSteps: CollapsedSteps,
    stepMover: StepMover,
    stepClipboard: StepClipboard,
    dragSession: DragSession,
    stepEditor: StepEditor,
    newStepDraft: NewStepDraft,
    stepHover: StepHover
  ): ReactiveHtmlElement[OList] = {
    val (completedStepBinder, completionController) = CompletedStep(forester.signal)
    // Dragging a step onto a stickied step doesn't have great UX, so we disable the
    // sticky-step CSS when dragging
    val draggingStatus = Var(StepDraggingStatus.NotDragging).distinct
    // Steps are built as their parents open, which can be after a focus change has been announced.
    // Those steps never see the event, so they check back with the latest change when they're built.
    var focusChange = FocusChange(None, Set.empty)
    // Steps collapsed around the focus are opened when the focus changes, or when the focused
    // step moves, so that the focus is never hidden
    val newFocusAncestors =
      Signal
        .combine(focusContext.focusID, forester.signal)
        .map((maybeFocus, forest) => (maybeFocus, maybeFocus.toList.flatMap(forest.ancestors)))
        .distinct
        .changes
        .map { (maybeFocus, ancestors) =>
          focusChange = FocusChange(maybeFocus, ancestors.toSet)
          focusChange.ancestors
        }

    /** Called as a step is about to be built. Returns whether it should take the focus. */
    def catchUpWithFocus(step: Step.ID): Boolean = {
      // Done before the step is built, as that's when it decides whether to start open
      if (focusChange.ancestors.contains(step)) collapsedSteps.set(step, false)
      val takesFocus = focusChange.focus.contains(step)
      if (takesFocus) focusChange = focusChange.copy(focus = None)
      takesFocus
    }

    val dom =
      ForestUpdateConsumer[Step.ID, Step, (L.HtmlElement, Signal[Int])](
        forester.signal.now(),
        (stepID, stepSignal, parentSignal, substepsSignal) =>
          StepElement(
            stepID,
            stepSignal,
            parentSignal.flatMapSwitch {
              case Some((_, positionOffset)) => positionOffset
              case None => Signal.fromValue(0)
            },
            substepsSignal,
            focusContext.signalFor(stepID),
            substepFocused = newFocusAncestors.filter(_.contains(stepID)).mapToUnit,
            focusOnCreation = catchUpWithFocus(stepID),
            focusController,
            collapsedSteps,
            completionController,
            draggingStatus,
            hasErrorsSignal = stepsWithErrorsSignal.map(_.contains(stepID)).distinct,
            editingEnabled,
            timings,
            loops,
            items,
            tooltip,
            contextMenu,
            stepClipboard,
            dragSession,
            newStepDraft,
            stepHover
          )
      )

    L.ol(
      L.cls(Styles.forest),
      L.children <-- Signal.combine(
        toSteps(forester, dom),
        newStepDraft.rowIn(None).map(_.map((index, row) => (index, L.li(L.cls(Styles.rootStep), row))))
      ).map(NewStepDraft.insertRow),
      PlanDropZone(forester, dragSession, stepEditor, draggingStatus.writer),
      L.inContext(StepDropLocationIndicator(draggingStatus.signal.changes, _)),
      // Drags can end anywhere on the page, such as in the step details, where they started
      dragSession.current.changes.filter(_.isEmpty).mapTo(StepDraggingStatus.NotDragging) --> draggingStatus,
      completedStepBinder,
      forester.updates --> (update => dom.eval(update)),
      refocusMovedSteps(stepMover, dom)
    )
  }

  /** Moving a step can re-insert its element, which drops the browser's focus, or those that it moved
    * past, which doesn't. Once the DOM has settled, this returns focus to the moved step, unless something
    * else has taken it, and scrolls to it. */
  private def refocusMovedSteps(
    stepMover: StepMover,
    dom: ForestUpdateConsumer[Step.ID, Step, (L.HtmlElement, Signal[Int])]
  ): L.Modifier[L.HtmlElement] =
    stepMover.moves.delay(ms = 0) --> { step =>
      dom.get(step).foreach { (element, _) =>
        val active = document.activeElement
        if (active == null || active == document.body) element.ref.focus()
        // A step's element starts with its header
        element.ref.firstElementChild match {
          case header: HTMLElement => KeepInView(element.ref, header)
          case _ => ()
        }
      }
    }

  private final case class FocusChange(focus: Option[Step.ID], ancestors: Set[Step.ID])

  @js.native @JSImport("/styles/planning/plan/interactiveForest.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val forest: String = js.native
    val rootStep: String = js.native
  }

  private def toSteps(
    forester: Forester[Step.ID, Step],
    dom: ForestUpdateConsumer[Step.ID, Step, (L.HtmlElement, Signal[Int])]
  ): Signal[List[L.LI]] =
    // We listen to the forester signal as well so that we can identify
    // situations where the root nodes have been reordered
    EventStream
      .merge(dom.nodeChanges, forester.signal.changes.mapToStrict(()))
      .toSignal(initial = ())
      .sample(forester.signal)
      .map(_.roots.flatMap(dom.get))
      .split(identity) { case ((element, _), _, _) =>
        L.li(L.cls(Styles.rootStep), element)
      }
}
