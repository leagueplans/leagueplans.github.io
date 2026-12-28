package com.leagueplans.ui.dom.planning.details

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.dom.OnLeave
import com.leagueplans.uicommon.dom.form.IgnoreHeldKey
import com.leagueplans.uicommon.utils.dom.InputMethod
import com.leagueplans.uicommon.utils.laminar.LaminarOps.withResizeObserver
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier}
import org.scalajs.dom.{HTMLTextAreaElement, KeyValue, ResizeObserverBoxOption, ResizeObserverOptions, window}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The focused step's description, edited where it's shown. Enter or leaving the box saves it;
  * Shift+Enter starts a new line; Escape puts the description back.
  */
object DescriptionField {
  /** @param takeWaitingRequest whether the focus was asked for before the box was there to hear it */
  def apply(
    stepSignal: Signal[Step],
    forester: Forester[Step.ID, Step],
    focusRequests: EventStream[Unit],
    takeWaitingRequest: () => Boolean
  ): L.TextArea = {
    val saves = EventBus[Unit]()
    val description = stepSignal.map(_.description).distinct
    var fittedWidth = 0.0

    L.textArea(
      L.cls(Styles.description),
      L.rows(1),
      L.spellCheck(false),
      L.aria.label("Step description"),
      L.placeholder("Describe this step"),
      L.value <-- description,
      // E focuses the box and selects its text, which a held E would replace
      IgnoreHeldKey(),
      L.inContext(ctx =>
        List(
          description --> (_ => fitHeight(ctx.ref)),
          L.onInput --> (_ => fitHeight(ctx.ref)),
          // A narrower column wraps the text onto more lines. The box is fitted in the next frame, as
          // browsers report an error when an observer resizes what it's watching.
          L.withResizeObserver(new ResizeObserverOptions { box = ResizeObserverBoxOption.`content-box` }) { entry =>
            if (entry.contentRect.width != fittedWidth) {
              fittedWidth = entry.contentRect.width
              window.requestAnimationFrame(_ => fitHeight(ctx.ref))
              ()
            }
          },
          L.onKeyDown.compose(_.withCurrentValueOf(description)) --> { (event, current) =>
            event.key match {
              case _ if InputMethod.isUsing(event) => ()
              case KeyValue.Enter if !event.shiftKey =>
                event.preventDefault()
                ctx.ref.blur()
              case KeyValue.Escape =>
                event.preventDefault()
                show(current, ctx.ref)
                ctx.ref.blur()
              case _ => ()
            }
          },
          OnLeave(() => saves.emit(())),
          saves.events.sample(stepSignal) --> { step =>
            val updated = ctx.ref.value.trim
            if (updated.nonEmpty && updated != step.description)
              forester.update(step.id, _.deepCopy(description = updated))
            else
              // There's nothing to save, so whatever was typed goes, such as blank lines at the end
              show(step.description, ctx.ref)
          },
          focusRequests --> { _ =>
            takeWaitingRequest()
            ctx.ref.focus()
            ctx.ref.select()
          },
          L.onMountCallback { _ =>
            fitHeight(ctx.ref)
            if (takeWaitingRequest()) {
              ctx.ref.focus()
              ctx.ref.select()
            }
          }
        )
      )
    )
  }

  private def show(description: String, area: HTMLTextAreaElement): Unit = {
    area.value = description
    fitHeight(area)
  }

  // Grows the box to fit its text, so that long descriptions don't scroll inside it
  private def fitHeight(area: HTMLTextAreaElement): Unit = {
    area.style.height = "auto"
    area.style.height = s"${area.scrollHeight + 2}px"
  }

  @js.native @JSImport("/styles/planning/details/descriptionField.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val description: String = js.native
  }
}
