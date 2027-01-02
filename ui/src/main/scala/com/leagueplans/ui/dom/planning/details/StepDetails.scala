package com.leagueplans.ui.dom.planning.details

import com.leagueplans.ui.dom.planning.{PlanningTips, StepEditor}
import com.leagueplans.ui.dom.planning.details.RowSelection.{Command, Kind, Row}
import com.leagueplans.ui.dom.planning.details.repeat.NotRunNotice
import com.leagueplans.ui.dom.planning.drag.DragSession
import com.leagueplans.ui.dom.planning.drag.DragSession.Dragged
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.dom.planning.plan.{FocusController, HotkeyModifiers}
import com.leagueplans.ui.dom.planning.section.SectionKey
import com.leagueplans.ui.model.plan.{Effect, ExpMultiplier, Plan, Requirement, Step}
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.{Cache, Player}
import com.leagueplans.ui.projection.calculation.EffectResolver
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.projection.client.{StepLoops, StepTimings}
import com.leagueplans.ui.projection.model.StepError
import com.leagueplans.uicommon.dom.*
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.raquo.airstream.core.{EventStream, Observer, Signal}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, textToTextNode}
import org.scalajs.dom.{HTMLElement, KeyValue}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Everything about the focused step: where it sits in the plan, its description, timings,
  * problems, effects and requirements */
object StepDetails {
  /** @param settings the plan's settings, which say how effects apply
    * @param stepEditor changes the step's effects and requirements
    * @param takeWaitingEditRequest whether a field was asked for before the details were there to hear
    *                               it. Once taken, it's no longer waiting.
    * @param tips whether to show the hints for newcomers
    * @param planHasEffects whether any step in the plan has an effect
    * @param openSection switches the planning page to a section, as if its icon in the rail were clicked
    */
  def apply(
    cache: Cache,
    stepSignal: Signal[Step],
    errorsSignal: Signal[List[StepError]],
    forester: Forester[Step.ID, Step],
    focusController: FocusController,
    timings: StepTimings,
    loops: StepLoops,
    selection: RowSelection,
    dragSession: DragSession,
    settings: Signal[Plan.Settings],
    playerBefore: Signal[Player],
    stepEditor: StepEditor,
    playersAround: Signal[Option[(Player, Player)]],
    fieldEditRequests: EventStream[EditRequest],
    takeWaitingEditRequest: EditRequest => Boolean,
    contextMenu: ContextMenu,
    popover: Popover,
    undoToasts: UndoToasts,
    tooltip: Tooltip,
    tips: PlanningTips,
    planHasEffects: Signal[Boolean],
    openSection: Observer[SectionKey]
  ): L.Div = {
    val effects = stepSignal.map(_.directEffects.underlying)
    val requirements = stepSignal.map(_.requirements)
    val editRequests = EventBus[Row]()

    // The row actions act outside any stream, so they read the step from here
    var current = Option.empty[Step]
    // Deleting, reordering or editing an effect can let others merge
    def updateEffects(f: List[Effect] => List[Effect]): Unit =
      current.foreach(step => stepEditor.editEffects(step.id)(f))
    def updateRequirements(f: List[Requirement] => List[Requirement]): Unit =
      current.foreach(step => stepEditor.editRequirements(step.id)(f))
    def update(kind: Kind)(edit: [T] => List[T] => List[T]): Unit =
      kind match {
        case Kind.Effects => updateEffects(edit(_))
        case Kind.Requirements => updateRequirements(edit(_))
      }

    // The row being deleted, until the list no longer has it
    var deleting = Option.empty[Row]
    def run(row: Row, command: Command): Unit =
      command match {
        case Command.Delete =>
          current.flatMap(nameOf(row, _, cache, contextMenu)).foreach(name =>
            undoToasts.report(s"Deleted $name", change = "the deletion")(
              update(row.kind)([T] => (list: List[T]) => {
                if (list.indices.contains(row.index)) deleting = Some(row)
                ListEdits.delete(list, row.index)
              })
            )
          )
        case Command.EditAmount =>
          editRequests.emit(row)
      }

    /** Keeps the same row selected when the list changes, or after a delete, selects the row that
      * takes its place */
    def followSelection[T](kind: Kind, before: List[T], after: List[T]): Unit = {
      val deleted = deleting.filter(_.kind == kind)
      deleting = None
      deleted match {
        case Some(row) =>
          selection.select(Option.when(after.nonEmpty)(row.copy(index = row.index.min(after.size - 1))))
        case None =>
          selection.selected.now().filter(_.kind == kind).foreach(row =>
            selection.select(RowSelection.follow(row.index, before, after).map(i => row.copy(index = i)))
          )
      }
    }

    val errorsByKind =
      errorsSignal.map(errors =>
        errors.foldLeft((Map.empty[Int, List[String]], Map.empty[Int, List[String]])) {
          case ((effectErrors, requirementErrors), StepError(StepError.Source.Effect(i, _), message)) =>
            (effectErrors.updated(i, effectErrors.getOrElse(i, List.empty) :+ message), requirementErrors)
          case ((effectErrors, requirementErrors), StepError(StepError.Source.Requirement(i, _), message)) =>
            (effectErrors, requirementErrors.updated(i, requirementErrors.getOrElse(i, List.empty) :+ message))
          // The repeat row words these from the loop's passes, which it keeps while they're recalculated
          case (errors, StepError(StepError.Source.Repetitions(_), _)) =>
            errors
        }
      )

    L.div(
      L.cls(Styles.details),
      stepSignal --> { step =>
        val previous = current.filter(_.id == step.id)
        current = Some(step)
        previous.foreach { previous =>
          if (previous.directEffects != step.directEffects)
            followSelection(Kind.Effects, previous.directEffects.underlying, step.directEffects.underlying)
          if (previous.requirements != step.requirements)
            followSelection(Kind.Requirements, previous.requirements, step.requirements)
        }
      },
      // The selection belongs to the step it was made on
      stepSignal.map(_.id).distinct.changes --> (_ => selection.select(None)),
      L.onUnmountCallback(_ => selection.select(None)),
      selection.commands.withCurrentValueOf(selection.selected) --> {
        case (command, Some(row)) => run(row, command)
        case (_, None) => ()
      },
      // While a dialog or a card is open, Esc closes that and does nothing else
      L.documentEvents(_.onKeyDown).filter(event =>
        event.key == KeyValue.Escape && !isTyping(event.target) && !HotkeyModifiers.modalIsOpen() && !popover.isOpen
      ) -->
        (_ => selection.select(None)),
      L.div(
        L.cls(Styles.header),
        Breadcrumbs(stepSignal, forester.signal, focusController, tooltip),
        DescriptionField(
          stepSignal,
          forester,
          fieldEditRequests.filter(_ == EditRequest.Description).mapToUnit,
          takeWaitingRequest = () => takeWaitingEditRequest(EditRequest.Description)
        ),
        NotRunNotice(stepSignal, forester.signal, loops.all, focusController),
        PropertyRows(
          stepSignal,
          forester,
          timings,
          loops,
          playerBefore,
          cache,
          popover,
          undoToasts,
          tooltip
        )
      ),
      L.sectionTag(
        L.cls(Styles.section),
        toHeader("Effects", effects.map(_.size), Kind.Effects, errorsByKind.map(_._1), selection),
        RowList[Effect](
          Kind.Effects,
          effects,
          Signal.combine(settings, playersAt(effects, playerBefore, settings, cache)).map((settings, playersAt) =>
            (effect, i) =>
              RowContent.of(
                effect,
                cache,
                ExpMultiplier.calculateMultiplier(settings.expMultipliers)(_, _, cache),
                playersAt.lift(i),
                Purchases(settings, cache),
                contextMenu
              )
          ),
          RowAmounts.of(_, cache.items),
          RowAmounts.withAmount(cache.items),
          errors = errorsByKind.map(_._1),
          showMet = Signal.fromValue(false),
          selection,
          editRequests.events.collect { case Row(Kind.Effects, i) => i },
          onReorder = Observer(reordered => updateEffects(_ => reordered)),
          onReplace = Observer((i, effect) => updateEffects(ListEdits.replace(_, i, effect))),
          onDelete = Observer(i => run(Row(Kind.Effects, i), Command.Delete)),
          onDragStarted = Observer((event, effect, i) =>
            current.foreach(step => dragSession.start(Dragged.DraggedEffect(step.id, i, effect), event))
          ),
          emptyText = "No effects",
          tooltip
        ),
        FirstEffectPrompt(effects.map(_.isEmpty).distinct, planHasEffects, tips, openSection)
      ),
      L.sectionTag(
        L.cls(Styles.section),
        toHeader("Requirements", requirements.map(_.size), Kind.Requirements, errorsByKind.map(_._2), selection),
        RowList[Requirement](
          Kind.Requirements,
          requirements,
          Signal.fromValue((requirement, _) => RowContent.of(requirement, cache)),
          RowAmounts.of,
          RowAmounts.withAmount,
          errors = errorsByKind.map(_._2),
          // A step that never runs is never checked, nor is any step until the plan has been worked out
          showMet = timings.get(stepSignal.map(_.id).distinct).map(_.totalReps > 0),
          selection,
          editRequests.events.collect { case Row(Kind.Requirements, i) => i },
          onReorder = Observer(reordered => updateRequirements(_ => reordered)),
          onReplace = Observer((i, requirement) => updateRequirements(ListEdits.replace(_, i, requirement))),
          onDelete = Observer(i => run(Row(Kind.Requirements, i), Command.Delete)),
          onDragStarted = Observer((event, requirement, i) =>
            current.foreach(step => dragSession.start(Dragged.DraggedRequirement(step.id, i, requirement), event))
          ),
          emptyText = "No requirements.",
          tooltip
        )
      ),
      SubstepSummaryElement(stepSignal, forester.signal, timings, playersAround, cache)
    )
  }

  /** What the message about deleting a row calls it, or nothing if there's no such row */
  private def nameOf(row: Row, step: Step, cache: Cache, contextMenu: ContextMenu): Option[String] =
    row.kind match {
      case Kind.Effects =>
        step.directEffects.underlying.lift(row.index).map(effect =>
          RowSummary.of(
            effect,
            cache.items,
            title = RowContent.of(effect, cache, multiplierOf = (_, _) => 1, playerAt = None, Purchases.none, contextMenu).title
          )
        )
      case Kind.Requirements =>
        step.requirements.lift(row.index).map(
          RowSummary.subject(_, cache.items).fold("the requirement")(subject => s"the $subject requirement")
        )
    }

  /** The player each of the step's effects applies to, by position, worked out by applying the
    * step's effects in order to the player at its start. Rows use it for what an effect comes to
    * where it applies: the exp after the multiplier, and how many items Max is. Repeated steps show
    * the first repetition. */
  private def playersAt(
    effects: Signal[List[Effect]],
    playerBefore: Signal[Player],
    settings: Signal[Plan.Settings],
    cache: Cache
  ): Signal[Vector[Player]] =
    Signal.combine(effects, playerBefore, settings).map { (effects, player, settings) =>
      val resolver = EffectResolver(settings, cache)
      effects.scanLeft(player)((player, effect) => resolver.resolve(player, effect)).toVector
    }

  private def isTyping(target: org.scalajs.dom.EventTarget): Boolean =
    target match {
      case e: HTMLElement => Set("input", "textarea", "select").contains(e.tagName.toLowerCase) || e.isContentEditable
      case _ => false
    }

  // Effects and requirements are added from the sections: items' and skills' cards
  /** @param errors the problems with each row, by its index. Their count shows beside the
    *               section's, and selects the next row with a problem, so that a long list can be
    *               worked through. */
  private def toHeader(
    title: String,
    count: Signal[Int],
    kind: Kind,
    errors: Signal[Map[Int, List[String]]],
    selection: RowSelection
  ): L.HtmlElement =
    L.headerTag(
      L.cls(Styles.sectionHeader),
      L.h3(L.cls(Styles.sectionTitle), title),
      L.span(L.cls(Styles.count), L.text <-- count.map(_.toString)),
      L.child.maybe <-- errors.map(_.values.map(_.size).sum).distinct.map(problems =>
        Option.when(problems > 0)(
          Button(
            _.handled.compose(_.sample(errors, selection.selected)) --> { (errors, selected) =>
              val rows = errors.keys.toList.sorted
              val after = selected.collect { case Row(`kind`, i) => i }
              val next = after.flatMap(i => rows.find(_ > i)).getOrElse(rows.head)
              selection.select(Some(Row(kind, next)))
            }
          ).amend(
            L.cls(Styles.problemCount),
            L.aria.label(s"${if (problems == 1) "1 problem" else s"$problems problems"}. Select the next row with a problem."),
            if (problems == 1) "1 problem" else s"$problems problems"
          )
        )
      )
    )

  @js.native @JSImport("/styles/planning/details/stepDetails.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val details: String = js.native
    val header: String = js.native
    val section: String = js.native
    val sectionHeader: String = js.native
    val sectionTitle: String = js.native
    val count: String = js.native
    val problemCount: String = js.native
  }
}
