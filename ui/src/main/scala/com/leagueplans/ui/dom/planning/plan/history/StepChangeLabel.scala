package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.model.common.forest.ForestChange
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.utils.scala.StringOps.takeWhole

/** Describes a change to a plan's steps, for example "Delete 12 steps" */
object StepChangeLabel {
  private val maxDescriptionLength = 30

  def describe(change: ForestChange[Step.ID, Step]): String = {
    val states = change.touched.nodes.toList.map(id =>
      (change.before.nodes.get(id).flatten, change.after.nodes.get(id).flatten)
    )
    val removed = states.count((before, after) => before.nonEmpty && after.isEmpty)
    val added = states.count((before, after) => before.isEmpty && after.nonEmpty)
    val kept = states.collect { case (Some(before), Some(after)) => (before, after) }
    val moved = kept.count((before, after) => before._2 != after._2)
    val edited = kept.collect { case ((before, _), (after, _)) if before != after => (before, after) }

    if (states.isEmpty) "Reorder steps"
    else if (removed == states.size) counted("Delete", removed)
    else if (added == states.size) counted("Add", added)
    else if (edited.isEmpty && moved == states.size) counted("Move", moved)
    else
      edited match {
        case List((before, after)) if states.size == 1 && moved == 0 =>
          s"${editLabel(before, after)} on \"${truncate(after.description)}\""
        case _ => counted("Edit", states.size)
      }
  }

  private def counted(verb: String, count: Int): String =
    if (count == 1) s"$verb step" else s"$verb $count steps"

  private def editLabel(before: Step, after: Step): String =
    List(
      Option.when(before.description != after.description)("Edit description"),
      Option.when(before.directEffects != after.directEffects)("Edit effects"),
      Option.when(before.requirements != after.requirements)("Edit requirements"),
      Option.when(before.repetitions != after.repetitions)("Change how many times a step runs"),
      Option.when(before.duration != after.duration)("Edit duration"),
      Option.when(before.location != after.location)("Edit location")
    ).flatten match {
      case List(label) => label
      case _ => "Edit step"
    }

  private def truncate(description: String): String =
    if (description.length <= maxDescriptionLength) description
    else s"${description.takeWhole(maxDescriptionLength - 1).trim}…"
}
