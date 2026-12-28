package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.details.RowSelection
import com.leagueplans.ui.dom.planning.plan.history.UndoController
import com.leagueplans.ui.model.plan.Step
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier}
import com.raquo.laminar.modifiers.Binder
import org.scalajs.dom.{Element, EventTarget, HTMLElement, HTMLInputElement, HTMLTextAreaElement, KeyValue, KeyboardEvent, document, window}

import scala.concurrent.duration.DurationDouble

object HotkeyModifiers {
  /** Marks something that keys pressed in it are for, such as an open menu, so that they don't reach
    * the step behind it as well */
  val ownKeysAttribute: String = "data-own-keys"

  /** Marks a text box that keeps the focus after saving, while nothing unsaved is typed in it. It has
    * no typing to take back, so undo and redo are for the plan. */
  val nothingTypedAttribute: String = "data-nothing-typed"

  /** @param enabled whether the shortcuts act, which they shouldn't while the plan is hidden
    * @param undoEnabled the same for undo and redo, which act on more than the steps
    */
  def apply(
    enabled: Signal[Boolean],
    undoEnabled: Signal[Boolean],
    focus: Signal[Option[Step.ID]],
    focusController: FocusController,
    stepMover: StepMover,
    stepClipboard: StepClipboard,
    newStepDraft: NewStepDraft,
    stepDeleter: StepDeleter,
    editDescription: Step.ID => Unit,
    undoController: UndoController,
    rowSelection: RowSelection
  ): L.Modifier[L.Element] = {
    val backspaceGuard = BackspaceGuard()
    List(
      toFocusChangeListener(enabled, focusController),
      toStepMovementListener(enabled, focus, stepMover),
      toClipboardListener(enabled, focus, stepClipboard),
      toStepModifierListeners(enabled, focus, newStepDraft, stepDeleter, editDescription, rowSelection, backspaceGuard),
      toBackspaceGuardListeners(backspaceGuard),
      toRowEditListener(enabled, rowSelection),
      toHistoryListener(undoEnabled, undoController)
    )
  }

  /** D shows or hides the step details */
  def detailsToggle(enabled: Signal[Boolean], toggle: () => Unit): Binder.Base =
    singleKeyPresses(enabled)
      .filter(ShortcutKey(_) == "d") --> (_ => toggle())

  private def keyDowns(enabled: Signal[Boolean]): EventStream[KeyboardEvent] =
    L.documentEvents(_.onKeyDown).compose(whileEnabled(enabled))

  /** Presses of a key on its own, once each however long it's held. Shortcuts listen for the press
    * rather than the release, since a key pressed in a text box can be released outside it: when
    * typing quickly, Enter can close the box before the last letter is let go. */
  private def singleKeyPresses(enabled: Signal[Boolean]): EventStream[KeyboardEvent] =
    keyDowns(enabled)
      .filterNot(shouldIgnore)
      .filter(event => !event.repeat && !event.ctrlKey && !event.metaKey && !event.altKey)

  private def whileEnabled(enabled: Signal[Boolean])(events: EventStream[KeyboardEvent]): EventStream[KeyboardEvent] =
    events.withCurrentValueOf(enabled).collect { case (event, true) => event }

  // Listens on keydown, because writing to the clipboard requires a user activation,
  // which keyup doesn't grant
  private def toClipboardListener(
    enabled: Signal[Boolean],
    focusSignal: Signal[Option[Step.ID]],
    stepClipboard: StepClipboard
  ): Binder.Base =
    keyDowns(enabled)
      .filterNot(shouldIgnore)
      .filter(event => (event.ctrlKey || event.metaKey) && !event.altKey && !event.shiftKey)
      .filter(_ => stepClipboard.isSupported)
      .compose(_.withCurrentValueOf(focusSignal)) --> {
        case (event, Some(step)) =>
          val maybeAction = ShortcutKey(event) match {
            // Leave copying and cutting to the browser if the user has selected some text
            case "c" if !hasTextSelection => Some(stepClipboard.copy)
            case "x" if !hasTextSelection => Some(stepClipboard.cut)
            case "v" => Some(stepClipboard.paste)
            case _ => None
          }
          maybeAction.foreach { action =>
            event.preventDefault()
            action(step): Unit
          }
        case (_, None) => /* Do nothing */
      }

  private def hasTextSelection: Boolean =
    Option(window.getSelection()).exists(!_.isCollapsed)

  // Macs keep Ctrl with the arrows for themselves, so Cmd does the same. Cmd with Alt moves the step.
  private def toFocusChangeListener(enabled: Signal[Boolean], controller: FocusController): Binder.Base =
    keyDowns(enabled)
      .filterNot(shouldIgnore)
      .filter(event => event.ctrlKey || (event.metaKey && !event.altKey)) --> { event =>
      val maybeMove: Option[() => Unit] = event.key match {
        case KeyValue.ArrowRight => Some(() => controller.firstChild())
        case KeyValue.ArrowLeft => Some(() => controller.parent())
        case KeyValue.ArrowDown => Some(() => controller.next(ignoreChildren = event.shiftKey))
        case KeyValue.ArrowUp => Some(() => controller.previous(ignoreChildren = event.shiftKey))
        case _ => None
      }
      maybeMove.foreach { move =>
        // Cmd + left/right would otherwise navigate the browser's history
        event.preventDefault()
        // Text selected in the last step would be copied in place of the next one
        Option(window.getSelection()).foreach(_.removeAllRanges())
        move()
      }
    }

  private def toStepMovementListener(
    enabled: Signal[Boolean],
    focusSignal: Signal[Option[Step.ID]],
    mover: StepMover
  ): Binder.Base =
    keyDowns(enabled)
      .filterNot(shouldIgnore)
      .filter(event => event.altKey && !event.ctrlKey)
      .compose(_.withCurrentValueOf(focusSignal)) --> {
        case (event, Some(step)) =>
          val maybeMove = event.key match {
            case KeyValue.ArrowUp => Some(mover.moveUp)
            case KeyValue.ArrowDown => Some(mover.moveDown)
            case KeyValue.ArrowRight => Some(mover.indent)
            case KeyValue.ArrowLeft => Some(mover.outdent)
            case _ => None
          }
          maybeMove.foreach { move =>
            // Alt + left/right would otherwise navigate the browser's history
            event.preventDefault()
            move(step)
          }
        case (_, None) => /* Do nothing */
      }

  private def toStepModifierListeners(
    enabled: Signal[Boolean],
    focusSignal: Signal[Option[Step.ID]],
    newStepDraft: NewStepDraft,
    stepDeleter: StepDeleter,
    editDescription: Step.ID => Unit,
    rowSelection: RowSelection,
    backspaceGuard: BackspaceGuard
  ): Binder.Base =
    singleKeyPresses(enabled)
      .filterNot(event => backspaceGuard.ignores(event.key))
      .compose(_.withCurrentValueOf(focusSignal)) --> { (event, focus) =>
        (ShortcutKey(event), focus) match {
          case ("n", focus) =>
            // The text box takes the focus straight away, so the letter would be typed into it
            event.preventDefault()
            newStepDraft.open(focus)
          case ("e", Some(step)) =>
            event.preventDefault()
            editDescription(step)
          case (KeyValue.Delete | KeyValue.Backspace, _) if rowSelection.send(RowSelection.Command.Delete) => ()
          case (KeyValue.Delete | KeyValue.Backspace, Some(step)) => stepDeleter.delete(step)
          case _ => /* Do nothing */
        }
      }

  /** Tells the guard about every key and click, ahead of anything that acts on one, or that stops it
    * getting any further */
  private def toBackspaceGuardListeners(guard: BackspaceGuard): L.Modifier[L.Element] =
    List(
      L.documentEvents(_.onKeyDown.useCapture) -->
        (event => guard.onKeyDown(event.key, event.repeat, isTextBox(event.target), event.timeStamp.millis)),
      L.documentEvents(_.onMouseDown.useCapture) --> (_ => guard.onClick())
    )

  /** Enter edits the selected effect or requirement's amount. Enter on a button or a step keeps
    * its usual meaning. */
  private def toRowEditListener(enabled: Signal[Boolean], rowSelection: RowSelection): Binder.Base =
    keyDowns(enabled)
      .filterNot(shouldIgnore)
      .filter(event => event.key == KeyValue.Enter && !event.altKey && !event.ctrlKey && !event.metaKey)
      .filter(event =>
        event.target == document.body ||
          event.target == document.documentElement ||
          isSelectableRow(event.target)
      ) --> { event =>
        if (rowSelection.send(RowSelection.Command.EditAmount)) event.preventDefault()
      }

  // Listens on keydown, so that holding the keys repeats the undo or redo, as it does in text
  // boxes. Text boxes are ignored, so they keep their own undo history, unless they've nothing to undo.
  private def toHistoryListener(enabled: Signal[Boolean], controller: UndoController): Binder.Base =
    keyDowns(enabled)
      .filterNot(event => shouldIgnore(event) && !hasNothingTyped(event.target))
      .filter(event => (event.ctrlKey || event.metaKey) && !event.altKey) --> { event =>
        (ShortcutKey(event), event.shiftKey) match {
          case ("z", false) =>
            event.preventDefault()
            controller.undo()
          case ("z", true) | ("y", false) =>
            event.preventDefault()
            controller.redo()
          case _ => /* Do nothing */
        }
      }

  private def isSelectableRow(target: org.scalajs.dom.EventTarget): Boolean =
    target match {
      case e: Element => e.hasAttribute(RowSelection.rowAttribute)
      case _ => false
    }

  private def hasNothingTyped(target: org.scalajs.dom.EventTarget): Boolean =
    target match {
      case e: Element => e.hasAttribute(nothingTypedAttribute)
      case _ => false
    }

  /** Inputs that keep the focus once clicked, but that nothing can be typed into */
  private val untypedInputs = Set("radio", "checkbox")

  private def shouldIgnore(event: KeyboardEvent): Boolean =
    event.target match {
      case e: Element =>
        e.tagName.toLowerCase == "select" ||
          isTextBox(e) ||
          isUsedByDropdown(event, e) ||
          e.closest(s"[$ownKeysAttribute]") != null ||
          modalIsOpen()
      case _ =>
        modalIsOpen()
    }

  /** The shared dropdown types ahead, as a native select does. It keeps the focus once something's
    * picked, and has no use for shortcuts while it's closed. */
  private def isUsedByDropdown(event: KeyboardEvent, element: Element): Boolean =
    element.getAttribute("role") == "combobox" &&
      (element.getAttribute("aria-expanded") == "true" || !(event.ctrlKey || event.metaKey))

  private def isTextBox(target: EventTarget): Boolean =
    target match {
      case e: HTMLInputElement => !untypedInputs.contains(e.`type`)
      case _: HTMLTextAreaElement => true
      case e: HTMLElement => e.isContentEditable
      case _ => false
    }

  private[planning] def modalIsOpen(): Boolean =
    Option(document.querySelector(":modal")).nonEmpty
}
