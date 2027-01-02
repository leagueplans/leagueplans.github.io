package com.leagueplans.ui.dom.planning.details

import com.leagueplans.ui.dom.planning.details.RowAmounts.Tone
import com.leagueplans.ui.dom.planning.details.RowKeys.Keyed
import com.leagueplans.uicommon.dom.{ArrowText, Button, DragSortableList, InlineEdit, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.HasID
import com.leagueplans.uicommon.utils.dom.ElementOps.scrollToNearest
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handledWith
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.{EventStream, Observer, Signal}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, StringSeqValueMapper, enrichSource, eventPropToProcessor, seqToModifier, textToTextNode}
import com.raquo.laminar.codecs.StringAsIsCodec
import org.scalajs.dom.DragEvent

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The effects or requirements of the focused step, as rows that can be selected, reordered by
  * dragging, and have their amounts edited in place.
  */
object RowList {
  /** @param content what a row shows, given its value and position, which can change with the
    *                player's state
    * @param errors the problems with each row, by position
    * @param showMet whether rows without problems say they're met, as requirements do once they've
    *                been checked
    * @param editRequests asks the row at a position to start editing its amount
    * @param onReplace told about a row's new value after its amount is edited
    * @param onDelete told about the position of a row whose delete button was clicked
    * @param onDragStarted told about a row, and its position, as it starts being dragged
    */
  def apply[T](
    kind: RowSelection.Kind,
    items: Signal[List[T]],
    content: Signal[(T, Int) => RowContent[T]],
    amount: T => Option[RowAmounts.Amount],
    withAmount: (T, String) => Either[String, T],
    errors: Signal[Map[Int, List[String]]],
    showMet: Signal[Boolean],
    selection: RowSelection,
    editRequests: EventStream[Int],
    onReorder: Observer[List[T]],
    onReplace: Observer[(Int, T)],
    onDelete: Observer[Int],
    onDragStarted: Observer[(DragEvent, T, Int)],
    emptyText: String,
    tooltip: Tooltip
  ): L.Div = {
    val rowKeys = RowKeys[T]()
    val keyed = items.map(rowKeys.of)
    given HasID.Aux[Keyed[T], Int] = HasID(_.key)
    val onEdit = Observer[(Int, T)] { (index, value) =>
      rowKeys.willReplace(index, value)
      onReplace.onNext((index, value))
    }

    L.div(
      L.cls(Styles.container),
      DragSortableList[Keyed[T]](
        id = s"step-details-$kind",
        keyed,
        onReorder.contramap(_.map(_.value)),
        (key, _, keyedValue, dragIcon) => {
          val index = keyed.map(_.indexWhere(_.key == key)).distinct
          toRow(
            kind, keyedValue.map(_.value), index, dragIcon, content, amount, withAmount, errors, showMet,
            selection, editRequests, onEdit, onDelete, tooltip
          )
        },
        onDragStarted.contramap((event, keyedValue, index) => (event, keyedValue.value, index))
      ).amend(L.cls(Styles.rows)),
      L.child.maybe <-- items.map(_.isEmpty).distinct.map(isEmpty =>
        Option.when(isEmpty)(L.p(L.cls(Styles.empty), emptyText))
      )
    )
  }

  /** What a row says under its title */
  private enum Line[T] {
    /** What the amount being typed comes to, or why it can't be saved */
    case Typed(result: Either[String, String])
    case Plain(detail: String)
    case Editable(detail: RowContent.EditableDetail[T])

    /** The line is only drawn again when this changes */
    def key: Any =
      this match {
        case Editable(detail) => detail.key
        case line => line
      }
  }

  private def toRow[T](
    kind: RowSelection.Kind,
    value: Signal[T],
    index: Signal[Int],
    dragIcon: L.SvgElement,
    content: Signal[(T, Int) => RowContent[T]],
    amount: T => Option[RowAmounts.Amount],
    withAmount: (T, String) => Either[String, T],
    errors: Signal[Map[Int, List[String]]],
    showMet: Signal[Boolean],
    selection: RowSelection,
    editRequests: EventStream[Int],
    onReplace: Observer[(Int, T)],
    onDelete: Observer[Int],
    tooltip: Tooltip
  ): L.Modifier[L.HtmlElement] = {
    val rowContent = Signal.combine(value, index, content).map((v, i, describe) => describe(v, i))
    val rowErrors = Signal.combine(index, errors).map((i, all) => all.getOrElse(i, List.empty)).distinct
    val isSelected =
      Signal.combine(index, selection.selected).map((i, selected) =>
        selected.contains(RowSelection.Row(kind, i))
      ).distinct
    val commits = EventBus[T]()
    // While the amount is being edited, whether the text can be saved
    val editStatus = Var(Option.empty[Either[String, T]])
    // The same for an edit in the detail, which shows under it, so as not to replace the edit
    val detailStatus = Var(Option.empty[Either[String, T]])

    val line = Signal.combine(editStatus, rowContent).map[Line[T]] {
      case (Some(result), _) => Line.Typed(result.map(edited => amount(edited).fold("")(_.label)))
      case (None, content) => content.editableDetail.fold(Line.Plain(content.detail))(Line.Editable(_))
    }

    List(
      L.cls(Styles.row),
      // Focusable so that clicking a row takes keyboard focus from the plan, where Enter would
      // otherwise toggle the step's focus
      L.tabIndex(-1),
      L.htmlAttr(RowSelection.rowAttribute, StringAsIsCodec)(""),
      L.cls(Styles.selected) <-- isSelected,
      // Selecting a row from elsewhere, such as from its section's problem count, brings it into view
      L.inContext(row => isSelected.changes.filter(identity) --> (_ => row.ref.scrollToNearest())),
      L.cls(Styles.hasErrors) <-- rowErrors.map(_.nonEmpty),
      L.onClick.compose(_.withCurrentValueOf(index)) --> ((_, i) => selection.select(Some(RowSelection.Row(kind, i)))),
      dragIcon.amend(L.svg.cls(Styles.grip)),
      L.span(L.cls(Styles.icon), L.child <-- rowContent.map(_.icon())),
      L.div(
        L.cls(Styles.text),
        L.div(
          L.cls(Styles.titleLine),
          L.span(L.cls(Styles.title), L.text <-- rowContent.map(_.title)),
          L.child.maybe <-- value.map(amount(_).isDefined).distinct.map(hasAmount =>
            Option.when(hasAmount)(
              InlineEdit[T](
                value = value,
                display = value.map(v => amount(v).map(toAmountLabel).getOrElse(L.emptyMod)),
                // A skill level is the only requirement with an amount
                label = rowContent.map(content =>
                  if (kind == RowSelection.Kind.Effects) s"${content.title} amount" else s"${content.title} level"
                ),
                toText = v => amount(v).map(_.editText).getOrElse(""),
                parse = withAmount,
                onCommit = commits.writer,
                onStatus = editStatus.writer,
                startEditing = editRequests.withCurrentValueOf(index).collect { case (requested, i) if requested == i => () },
                inputMode = "decimal",
                step = (v, text, by) => amount(v).flatMap(RowAmounts.step(_, text, by))
              ).amend(L.cls(Styles.amount))
            )
          ),
          L.child.maybe <-- Signal.combine(showMet, rowErrors).map((showMet, errors) =>
            Option.when(showMet && errors.isEmpty)(L.span(L.cls(Styles.met), "✓ met"))
          )
        ),
        L.child <-- line.splitOne(_.key) {
          case (_, Line.Typed(Right(label)), _) =>
            L.div(L.cls(Styles.detail, Styles.valid), s"✓ $label · Enter to save, Esc to cancel")
          case (_, Line.Typed(Left(error)), _) =>
            L.div(L.cls(Styles.detail, Styles.invalid), error)
          case (_, Line.Plain(detail), _) =>
            L.div(L.cls(Styles.detail), ArrowText(detail))
          case (_, Line.Editable(detail), line) =>
            val around = line.map { case Line.Editable(latest) => latest.around; case _ => detail.around }.distinct
            L.div(L.cls(Styles.detail), detail.draw(value, around, commits.writer, detailStatus.writer))
        },
        L.child.maybe <-- detailStatus.signal.map(_.map {
          case Right(_) => L.div(L.cls(Styles.detail, Styles.valid), "✓ Enter to save, Esc to cancel")
          case Left(error) => L.div(L.cls(Styles.detail, Styles.invalid), error)
        }),
        L.children <-- rowErrors.map(_.map(message => L.div(L.cls(Styles.error), message)))
      ),
      Button(_.handledWith(_.sample(index)) --> onDelete).amend(
        L.cls(Styles.deleteButton),
        // Leaving an edit saves it, which can replace the row, and this button, before the click lands
        L.onMouseDown.filter(_ => editStatus.now().nonEmpty || detailStatus.now().nonEmpty).preventDefault --> Observer.empty,
        L.aria.label("Delete"),
        FontAwesome.icon(FreeSolid.faTrashCan),
        tooltip.register(
          L.span(L.cls(Styles.tooltip), "Delete (Delete)"),
          FloatingConfig.basicTooltip(Placement.left)
        )
      ),
      commits.events.withCurrentValueOf(index).map((v, i) => (i, v)) --> onReplace
    )
  }

  private def toAmountLabel(amount: RowAmounts.Amount): L.Modifier[L.HtmlElement] =
    L.span(
      L.cls(
        Styles.amountLabel,
        amount.tone match {
          case Tone.Gain => Styles.gain
          case Tone.Loss => Styles.loss
          case Tone.Neutral => Styles.neutral
        }
      ),
      amount.label
    )

  @js.native @JSImport("/styles/planning/details/rowList.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val container: String = js.native
    val rows: String = js.native
    val empty: String = js.native
    val row: String = js.native
    val selected: String = js.native
    val hasErrors: String = js.native
    val grip: String = js.native
    val icon: String = js.native
    val text: String = js.native
    val titleLine: String = js.native
    val title: String = js.native
    val amount: String = js.native
    val amountLabel: String = js.native
    val gain: String = js.native
    val loss: String = js.native
    val neutral: String = js.native
    val met: String = js.native
    val detail: String = js.native
    val valid: String = js.native
    val invalid: String = js.native
    val error: String = js.native
    val deleteButton: String = js.native
    val tooltip: String = js.native
  }
}
