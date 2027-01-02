package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.dom.planning.plan.step.KeepInView
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.dom.OnLeave
import com.leagueplans.uicommon.dom.form.IgnoreHeldKey
import com.leagueplans.uicommon.utils.dom.InputMethod
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.state.{StrictSignal, Var}
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, textToTextNode}
import org.scalajs.dom.{HTMLTextAreaElement, KeyValue, KeyboardEvent, document, window}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object NewStepDraft {
  /** Puts the row among a list's items at its index */
  def insertRow(items: List[L.LI], row: Option[(Int, L.LI)]): List[L.LI] =
    row.fold(items)((index, item) => items.patch(index, List(item), 0))

  @js.native @JSImport("/styles/planning/plan/newStepDraft.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val row: String = js.native
    val field: String = js.native
    val hint: String = js.native
    val key: String = js.native
  }
}

/** A step being typed into the plan, as a row where it will go. It starts as the last substep
  * of the focused step. Enter adds it, Shift+Enter starts a new line, Esc cancels, and Tab and
  * Shift+Tab move it in and out.
  * Clicking away adds it too, unless nothing has been typed. */
final class NewStepDraft(forester: Forester[Step.ID, Step]) {
  import NewStepDraft.Styles

  private val positionState = Var(Option.empty[NewStepPosition])
  val position: StrictSignal[Option[NewStepPosition]] = positionState.signal

  /** The steps that have to be open for the row to be seen, each time it opens or moves */
  val shownIn: EventStream[List[Step.ID]] =
    position.changes.collect { case Some(NewStepPosition(Some(parent), _)) =>
      parent +: forester.signal.now().ancestors(parent)
    }

  private val text = Var("")
  // The row is rebuilt whenever it moves, so this tracks the box that's currently shown
  private var currentInput = Option.empty[HTMLTextAreaElement]

  /** Opens the row as the last substep of the parent, or at the end of the plan. Anything
    * already typed is kept. */
  def open(maybeParent: Option[Step.ID]): Unit =
    positionState.set(Some(NewStepPosition.lastIn(maybeParent, forester.signal.now())))

  /** The row, and its index, when it's among the substeps of the parent, or among the plan's
    * top-level steps if there's no parent */
  def rowIn(parent: Option[Step.ID]): Signal[Option[(Int, L.Div)]] =
    position.map(_.filter(_.parent == parent)).distinct.map(_.map(position => (position.index, toRow())))

  private def close(): Unit = {
    positionState.set(None)
    text.set("")
    currentInput = None
  }

  private def add(): Unit = {
    val description = text.now().trim
    positionState.now().foreach(position =>
      if (description.nonEmpty) forester.batch(NewStepPosition.insert(Step(description), position, _))
    )
    close()
  }

  private def addIfLeft(): Unit =
    if (positionState.now().isDefined && !currentInput.contains(document.activeElement)) add()

  private def move(to: (NewStepPosition, Forest[Step.ID, Step]) => Option[NewStepPosition]): Unit =
    positionState.now().flatMap(to(_, forester.signal.now())).foreach(position => positionState.set(Some(position)))

  private def onKeyDown(event: KeyboardEvent): Unit = {
    // The row sits inside its parent's step, whose key handlers would otherwise act on the typing.
    // Enter, for example, toggles the step's focus and cancels the new line from Shift+Enter.
    event.stopPropagation()
    val action: Option[() => Unit] = event.key match {
      case _ if InputMethod.isUsing(event) => None
      // Shift+Enter is left to the box, which starts a new line
      case KeyValue.Enter if !event.shiftKey => Some(() => add())
      case KeyValue.Escape => Some(() => close())
      case KeyValue.Tab if event.shiftKey => Some(() => move(NewStepPosition.outdent))
      case KeyValue.Tab => Some(() => move(NewStepPosition.indent))
      case _ => None
    }
    action.foreach { run =>
      event.preventDefault()
      run()
    }
  }

  private def toRow(): L.Div =
    L.div(
      L.cls(Styles.row),
      // The row sits inside its parent's step, so clicks would otherwise toggle the parent's focus
      L.onClick.stopPropagation --> (_ => ()),
      L.onContextMenu.stopPropagation --> (_ => ()),
      L.textArea(
        L.cls(Styles.field),
        L.rows(1),
        L.placeholder("Describe the step"),
        L.aria.label("New step"),
        L.value <-- text.signal,
        // N opens the box, and a held N would type into it
        IgnoreHeldKey(),
        L.inContext(ctx => L.onInput.mapToValue --> { value =>
          text.set(value)
          fitHeight(ctx.ref)
        }),
        L.onKeyDown --> onKeyDown,
        // Moving the row rebuilds it, which also blurs the old box, so wait to see where the
        // focus lands before treating this as clicking away
        OnLeave(() => addIfLeft(), withoutMouse = () => js.timers.setTimeout(0)(addIfLeft()): Unit),
        // When it's the page that's being left, there's no time to wait. Bootstrap has already decided
        // whether to warn about unsaved changes, so this has to ask for itself.
        L.windowEvents(_.onBeforeUnload) --> { event =>
          if (text.now().trim.nonEmpty) {
            add()
            event.preventDefault()
          }
        },
        L.onMountCallback { ctx =>
          val input = ctx.thisNode.ref
          currentInput = Some(input)
          // A box inside a collapsed step is hidden until the step starts to open, which is after this,
          // and can't take the focus before. A timer would be too late: when Tab moves the box, the
          // old one's onBlur would go first, and add the step.
          js.Promise.resolve[Unit](()).`then`[Unit] { _ =>
            fitHeight(input)
            input.focus()
            input.setSelectionRange(input.value.length, input.value.length)
          }: Unit
        }
      ),
      L.div(
        L.cls(Styles.hint),
        key("Enter"), " add · ", key("Shift"), "+", key("Enter"), " new line · ", key("Esc"), " cancel · ",
        key("Tab"), " / ", key("Shift"), "+", key("Tab"), " move it in or out"
      ),
      // The box takes the focus as it's mounted, which only scrolls the box itself into view. The next
      // frame is soon enough, and by then the box is sure to have the focus.
      L.onMountCallback { ctx =>
        val row = ctx.thisNode.ref
        window.requestAnimationFrame(_ => currentInput.filter(row.contains).foreach(KeepInView.aroundBox(row, _))): Unit
      }
    )

  // Grows the box to fit its lines, like the description in the step details
  private def fitHeight(area: HTMLTextAreaElement): Unit = {
    area.style.height = "auto"
    area.style.height = s"${area.scrollHeight}px"
  }

  private def key(name: String): L.HtmlElement =
    L.kbd(L.cls(Styles.key), name)
}
