package com.leagueplans.ui.storage.model

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.plan.Step

import scala.annotation.tailrec
import scala.collection.mutable

object StepMappings {
  given Encoder[StepMappings] = Encoder.derived
  given Decoder[StepMappings] = Decoder.derived
}

final case class StepMappings(toChildren: Map[Step.ID, List[Step.ID]], roots: List[Step.ID]) {
  /** Until December 2026, updating or copying a plan could lose a root whose file couldn't be read,
    * along with its list of substeps, but keep its place in the list of roots. Those plans open
    * without the root, rather than being refused for a missing step.
    *
    * @param saved the steps that are saved, including any that can't be read
    */
  def withoutLostRoots(saved: Set[Step.ID]): StepMappings =
    copy(roots = roots.filter(id => toChildren.contains(id) || saved.contains(id)))

  /** The same structure without any faults, so that every step is in exactly one place, can be
    * reached from the roots, and has a list of substeps. Changes nothing if there are no faults.
    *
    *  - A step listed in several places keeps only the first of them, in plan order. This also
    *    breaks any cycles.
    *  - A step with substeps that can't be reached from the roots becomes a root, after the others.
    *  - A step that isn't listed anywhere and has no substeps is left out. It's what remains of a
    *    step that was being added or deleted when the app was closed.
    */
  def reconciled: StepMappings = {
    val newRoots = mutable.ListBuffer.empty[Step.ID]
    val newChildren = mutable.Map.empty[Step.ID, mutable.ListBuffer[Step.ID]]

    /** Places each step where it's first found, depth first, along with the list it belongs in */
    @tailrec
    def place(remaining: List[(Step.ID, mutable.ListBuffer[Step.ID])]): Unit =
      remaining match {
        case Nil => ()
        case (id, _) :: others if newChildren.contains(id) => place(others)
        case (id, siblings) :: others =>
          val children = mutable.ListBuffer.empty[Step.ID]
          siblings += id
          newChildren += id -> children
          place(toChildren.getOrElse(id, List.empty).map(_ -> children) ++ others)
      }

    val listed = toChildren.valuesIterator.flatten.toSet
    // Sorted so that the result doesn't depend on the order of the map
    val parents = toChildren.collect { case (id, _ :: _) => id }.toList.sortBy(id => id: String)
    val (inside, outermost) = parents.partition(listed.contains)

    // Any parent that still hasn't been placed after the outermost ones is part of a cycle, or
    // inside one
    place((roots ++ outermost ++ inside).map(_ -> newRoots))
    StepMappings(newChildren.view.mapValues(_.toList).toMap, newRoots.toList)
  }
}
