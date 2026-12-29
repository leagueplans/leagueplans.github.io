package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.MapScene.{Focus, Phase, Place, PlanOrder}
import com.leagueplans.ui.dom.planning.map.PlaceVisits.Visit
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.dom.{Button, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor, nodeOptionToModifier, nodeSeqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** What's at a place, as a rail of visits in plan order. Each visit is headed by where it sits in
  * the plan, and marked as the map marks it: the dot or a stop pill on the focused route, a plain
  * mark elsewhere. Between visits, how many steps the plan makes elsewhere. A visit on the focused
  * route says where the plan comes from and goes to. The card opens on the visit nearest the
  * focus, with buttons for the rest. Clicking a step focuses it.
  */
object PlaceCard {
  /** @param pathOf the descriptions of the steps that hold all the given located steps, top level
    *               first
    * @param mapName the name of a view
    * @param tooltip shows what the card's icons mean
    */
  def apply(
    place: Place,
    plan: PlanOrder,
    focus: Option[Focus],
    pathOf: Vector[Int] => List[String],
    mapName: Int => String,
    onFocus: Step.ID => Unit,
    tooltip: Tooltip
  ): L.Div = {
    val visits = PlaceVisits(place, plan, focus)
    val window = PlaceVisits.window(visits)
    val shown = Var((window.start, window.end))
    val content = Content(plan, focus, pathOf, mapName, onFocus, tooltip)
    L.div(
      L.cls(Styles.card),
      L.div(L.cls(Styles.note), note(visits)),
      L.div(
        L.cls(Styles.rail),
        L.children <-- shown.signal.map((from, until) =>
          Option.when(from > 0)(content.more(s"Show ${from.withCommas} earlier ${word(from, "visit")}", () => shown.set((0, until)))).toList ++
            (from until until).toList.flatMap(index => content.visit(visits(index), gapShown = index > from)) ++
            Option.when(until < visits.size)(
              content.more(s"Show ${(visits.size - until).withCommas} later ${word(visits.size - until, "visit")}", () => shown.set((from, visits.size)))
            ).toList
        )
      )
    )
  }

  /** The noun, made plural unless the count is one */
  private def word(count: Int, noun: String): String =
    if (count == 1) noun else s"${noun}s"

  /** How many visits, and how many steps they hold */
  private def note(visits: Vector[Visit]): String = {
    val steps = visits.map(_.members.size).sum
    s"${visits.size.withCommas} ${word(visits.size, "visit")} · ${steps.withCommas} ${word(steps, "step")}"
  }

  private def describe(description: String): String =
    if (description.isBlank) "(no description)"
    else if (description.length > 80) s"${description.take(79)}…"
    else description

  private final case class Content(
    plan: PlanOrder,
    focus: Option[Focus],
    pathOf: Vector[Int] => List[String],
    mapName: Int => String,
    onFocus: Step.ID => Unit,
    tooltip: Tooltip
  ) {
    def more(text: String, onClick: () => Unit): L.Div =
      L.div(L.cls(Styles.wide), Button(_.handled --> (_ => onClick())).amend(L.cls(Styles.more), text))

    /** @param gapShown whether the visit before it is shown, so the steps between are counted */
    def visit(visit: Visit, gapShown: Boolean): List[L.Div] = {
      val (from, to) = visit.routeSpan.fold((None, None))((first, last) => (Some(first - 1), Some(last + 1)))
      val tagged = (from.map(_ -> "previous") ++ to.map(_ -> "next")).filter((index, _) => visit.members.contains(index)).toMap
      List(
        Option.when(gapShown && visit.gap > 0)(
          L.div(L.cls(Styles.gap), s"${visit.gap.withCommas} ${word(visit.gap, "step")} elsewhere")
        ),
        Some(L.div(L.cls(Styles.markCell), mark(visit))),
        Some(L.div(
          L.cls(Styles.body),
          L.cls(Styles.faded) := visit.phase == Phase.Before,
          path(pathOf(visit.members)),
          visit.members.map(index => row(index, tagged.get(index))),
          ways(from.filterNot(tagged.contains), to.filterNot(tagged.contains))
        ))
      ).flatten
    }

    private def mark(visit: Visit): L.Span =
      visit.stop match {
        case Some(1) => L.span(L.cls(Styles.stopDot))
        case Some(stop) => L.span(L.cls(Styles.stopPill), (stop - 1).toString)
        case None => L.span(L.cls(Styles.railDot))
      }

    /** The nearest part in bold. What doesn't fit is cut from the start, since the nearest parts
      * say the most, and the whole path then shows in a tooltip. */
    private def path(parts: List[String]): Option[L.Div] =
      Option.when(parts.nonEmpty) {
        // Measured as the pointer arrives, since the card's width decides what fits
        val cut = Var(false)
        L.div(
          L.cls(Styles.path),
          L.span(
            L.cls(Styles.pathText),
            parts.zipWithIndex.flatMap((part, index) =>
              Option.when(index > 0)(L.span(L.cls(Styles.separator), "›")).toList :+
                L.span(L.cls(Styles.near) := index == parts.size - 1, part)
            )
          ),
          L.inContext(div => L.onMouseEnter --> (_ => cut.set(div.ref.scrollWidth > div.ref.clientWidth))),
          tooltip.register(L.span(parts.mkString(" › ")), FloatingConfig.basicTooltip(Placement.top), suppressed = cut.signal.map(!_))
        )
      }

    private def row(index: Int, tag: Option[String]): L.Button = {
      val located = plan.located(index)
      Button(_.handled --> (_ => onFocus(located.step))).amend(
        L.cls(Styles.row),
        L.cls(Styles.focusedRow) := focus.exists(_.start == located.position),
        describe(located.description),
        tag.map(text => L.span(L.cls(Styles.tag), text))
      )
    }

    /** Where the plan was before the visit's steps on the route, and where it goes after, as steps
      * to click, with stairs where that changes level and a folded map where it changes map */
    private def ways(from: Option[Int], to: Option[Int]): Option[L.Div] = {
      // The visit's own steps can be on several floors, so each way is compared with the step next to it
      val entries =
        List(from.map(from => ("From", from, from + 1)), to.map(to => ("To", to, to - 1))).flatten.flatMap((label, index, beside) =>
          plan.located.lift(index).toList.flatMap { other =>
            val icon =
              PlaceVisits.change(plan.located(beside), other).map {
                case PlaceVisits.Change.Level(up) => L.span(L.cls(Styles.wayIcon), PlaceMarkers.stairs(up))
                case PlaceVisits.Change.Map(view) =>
                  L.span(
                    L.cls(Styles.wayIcon),
                    PlaceMarkers.foldedMap,
                    tooltip.register(L.span(s"On ${mapName(view)}"), FloatingConfig.basicTooltip(Placement.top))
                  )
              }
            List(
              L.span(L.cls(Styles.wayLabel), label),
              Button(_.handled --> (_ => onFocus(other.step))).amend(
                L.cls(Styles.wayStep),
                icon,
                describe(other.description)
              )
            )
          }
        )
      Option.when(entries.nonEmpty)(L.div(L.cls(Styles.ways), entries))
    }
  }

  @js.native @JSImport("/styles/planning/map/placeCard.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val card: String = js.native
    val note: String = js.native
    val rail: String = js.native
    val wide: String = js.native
    val gap: String = js.native
    val markCell: String = js.native
    val railDot: String = js.native
    val stopDot: String = js.native
    val stopPill: String = js.native
    val body: String = js.native
    val faded: String = js.native
    val path: String = js.native
    val pathText: String = js.native
    val separator: String = js.native
    val near: String = js.native
    val row: String = js.native
    val focusedRow: String = js.native
    val tag: String = js.native
    val ways: String = js.native
    val wayLabel: String = js.native
    val wayStep: String = js.native
    val wayIcon: String = js.native
    val more: String = js.native
  }
}
