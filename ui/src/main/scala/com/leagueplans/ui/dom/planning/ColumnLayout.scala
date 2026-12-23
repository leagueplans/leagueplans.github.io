package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.storage.local.LocalStorage
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor}
import org.scalajs.dom.window

import scala.concurrent.duration.{DurationInt, FiniteDuration}

object ColumnLayout {
  val planWidths: Range = 240 to 640
  val detailsWidths: Range = 260 to 620
  /** The width of the step details column while it's collapsed. PlanningPage.scala gives it to the
    * stylesheets as --collapsed-details-width. */
  val collapsedWidth: Int = 36
  /** How long the step details take to slide and fade in or out. PlanningPage.scala gives it to
    * the stylesheets as --details-animation. */
  val detailsAnimation: FiniteDuration = 260.millis

  /** The least width left for the sections, including their rail */
  private val minSectionsWidth = 360
  /** In windows up to this wide, the step details sit under the plan instead of beside it. The
    * stylesheets (planningPage.module.css and detailsColumn.module.css) have the same limit. */
  private val maxStackedWindowWidth = 1100

  private val key = "planning-columns"
  private val defaults = (plan = 565, details = 350)

  /** Loads the widths last used in this browser. They apply to every plan. */
  def load(): ColumnLayout = {
    val stored =
      LocalStorage.get(key).flatMap(_.split(',') match {
        case Array(plan, details) =>
          for {
            p <- plan.toIntOption
            d <- details.toIntOption
          } yield (plan = clamp(p, planWidths), details = clamp(d, detailsWidths))
        case _ => None
      })
    new ColumnLayout(stored.getOrElse(defaults))
  }

  /** The widths to show the columns at, which are narrower than the user chose where the window
    * would leave too little for the sections. The step details give way first, and then the plan.
    *
    * The plan makes room for the step details even while they're collapsed, so that it doesn't
    * change width as they open. */
  def fit(plan: Int, details: Int, windowWidth: Int): (plan: Int, details: Int) = {
    val available = windowWidth - minSectionsWidth
    if (windowWidth <= maxStackedWindowWidth)
      (plan = clamp(plan.min(available), planWidths), details = clamp(details, detailsWidths))
    else {
      val shownPlan = clamp(plan.min(available - detailsWidths.min), planWidths)
      (plan = shownPlan, details = clamp(details.min(available - shownPlan), detailsWidths))
    }
  }

  private def clamp(width: Int, range: Range): Int =
    width.max(range.min).min(range.max)
}

/** The widths of the plan and step details columns, and whether the step details are collapsed.
  * The details column keeps its width while collapsed, so expanding it restores that width.
  *
  * The widths the user chose are kept, and saved, even while the window is too small for them, so
  * they come back once it's large enough.
  *
  * The step details start collapsed, and only open when asked. Opening them along with the first
  * focused step would animate the column while the sections are busy rendering that step, so the
  * animation would stutter.
  */
final class ColumnLayout private (initial: (plan: Int, details: Int)) {
  import ColumnLayout.*

  // Kept outside the Vars because a Var set from an event handler only updates once the current
  // transaction ends, so reading the Vars back would save stale values
  private var current = (plan = initial.plan, details = initial.details, collapsed = true)

  private val planWidthVar = Var(current.plan)
  private val detailsWidthVar = Var(current.details)
  private val collapsedVar = Var(current.collapsed)

  private def update(plan: Int = current.plan, details: Int = current.details, collapsed: Boolean = current.collapsed): Unit = {
    current = (plan = plan, details = details, collapsed = collapsed)
    planWidthVar.set(plan)
    detailsWidthVar.set(details)
    collapsedVar.set(collapsed)
  }

  private def windowWidthNow(): Int =
    window.innerWidth.toInt

  private def shownNow(): (plan: Int, details: Int) =
    fit(current.plan, current.details, windowWidthNow())

  private val shown: Signal[(plan: Int, details: Int)] =
    Signal.combine(
      planWidthVar,
      detailsWidthVar,
      L.windowEvents(_.onResize).mapTo(windowWidthNow()).toSignal(windowWidthNow())
    ).map(fit)

  // Each update sets every Var, so only changes are passed on. A repeat of the collapsed state
  // would start the details' fade-out again, flashing them open on every frame of a resize.
  val planWidth: Signal[Int] = shown.map(_.plan).distinct
  val detailsCollapsed: Signal[Boolean] = collapsedVar.signal.distinct
  /** The width the details column has while it's expanded, even while it's collapsed */
  val expandedDetailsWidth: Signal[Int] = shown.map(_.details).distinct

  def isDetailsCollapsed: Boolean = current.collapsed
  def currentPlanWidth(): Int = shownNow().plan
  def currentDetailsWidth(): Int = shownNow().details

  // Only as far as the window has room for, or dragging back would do nothing at first
  def resizePlan(requested: Int): Unit =
    update(plan = fit(requested, current.details, windowWidthNow()).plan)

  def resizeDetails(requested: Int): Unit =
    update(details = fit(current.plan, requested, windowWidthNow()).details)

  def toggleDetails(): Unit =
    update(collapsed = !current.collapsed)

  def collapseDetails(): Unit =
    if (!current.collapsed) update(collapsed = true)

  def save(): Unit =
    LocalStorage.set(key, s"${current.plan},${current.details}")
}
