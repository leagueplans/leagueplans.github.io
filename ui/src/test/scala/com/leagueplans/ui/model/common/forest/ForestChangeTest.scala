package com.leagueplans.ui.model.common.forest

import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.common.forest.Forest.Update.*
import com.leagueplans.ui.model.common.forest.ForestDiffTest.sample
import com.leagueplans.ui.model.common.forest.ForestPropertyTest.{opsGen, toUpdates}
import com.leagueplans.ui.model.plan.Step
import org.scalatest.OptionValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks

final class ForestChangeTest
  extends AnyFreeSpec
    with Matchers
    with OptionValues
    with ScalaCheckDrivenPropertyChecks {

  override implicit val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 200)

  private type Tree = Forest[Int, Char]

  /** The change that the updates make, if they make any difference, and the forest after it */
  private def change(forest: Tree, updates: Update[Int, Char]*): (Option[ForestChange[Int, Char]], Tree) = {
    val updated = ForestResolver.resolve(forest, updates.toList)
    (ForestChange.between(forest, updated, Touched.from(updates)), updated)
  }

  /** Removes 3, the middle child of 1 */
  private val (maybeRemoval, removed) = change(sample, RemoveLink(3, 1), RemoveNode(3))
  private val removal = maybeRemoval.get

  "ForestChange" - {
    "is undone" in {
      ForestResolver.resolve(removed, removal.undo(removed).value) shouldEqual sample
    }

    "is redone" in {
      ForestResolver.resolve(sample, removal.redo(sample).value) shouldEqual removed
    }

    "undoes and redoes sequences of changes" in forAll(opsGen) { ops =>
      // Each group of operations is one change
      val (last, changes) =
        ops.grouped(3).foldLeft((Forest.empty[Step.ID, Step], List.empty[(Forest[Step.ID, Step], ForestChange[Step.ID, Step])])) {
          case ((forest, changes), group) =>
            val (updated, updates) = group.foldLeft((forest, List.empty[Update[Step.ID, Step]])) {
              case ((forest, acc), op) =>
                val updates = toUpdates(forest, op)
                (ForestResolver.resolve(forest, updates), acc ++ updates)
            }
            val maybeChange = ForestChange.between(forest, updated, Touched.from(updates))
            maybeChange.isEmpty shouldBe (updated == forest)
            (updated, maybeChange.map(forest -> _).toList ++ changes)
        }

      val first = changes.foldLeft(last) { case (after, (before, change)) =>
        val undone = ForestResolver.resolve(after, change.undo(after).value)
        undone shouldEqual before
        undone
      }
      changes.reverse.foldLeft(first) { case (before, (_, change)) =>
        ForestResolver.resolve(before, change.redo(before).value)
      } shouldEqual last
    }

    "only holds net changes" - {
      "ignoring a node that was added and removed" in {
        change(sample, AddNode(9, 'j'), AddLink(9, 5), RemoveLink(9, 5), RemoveNode(9))._1 shouldBe None
      }

      "ignoring a list that was reordered and restored" in {
        change(sample, Reorder(List(4, 3, 2), Some(1)), Reorder(List(2, 3, 4), Some(1)))._1 shouldBe None
      }

      "ignoring the roots when a node is added under a parent" in {
        change(sample, AddNode(9, 'j'), AddLink(9, 5))._1.value.touched shouldEqual Touched(Set(9), Set(Some(9), Some(5)))
      }
    }

    "weighs 20 for each touched node" in {
      change(sample, UpdateData(5, 'z'))._1.value.weight shouldBe 20
    }

    "on conflict" - {
      "isn't undone when a touched node has changed since" in {
        val (edit, forest) = change(sample, UpdateData(3, 'z'))
        edit.value.undo(ForestResolver.resolve(forest, UpdateData(3, 'y'))) shouldBe None
      }

      "isn't undone when a touched list has changed since" in {
        removal.undo(ForestResolver.resolve(removed, List(AddNode(9, 'j'), AddLink(9, 1)))) shouldBe None
      }

      "isn't redone when a touched list has changed since" in {
        removal.redo(ForestResolver.resolve(sample, Reorder(List(4, 3, 2), Some(1)))) shouldBe None
      }

      "keeps changes made elsewhere" in {
        val remote = ForestResolver.resolve(removed, List(UpdateData(2, 'y'), AddNode(9, 'j'), AddLink(9, 5)))
        ForestResolver.resolve(remote, removal.undo(remote).value) shouldEqual
          ForestResolver.resolve(sample, List(UpdateData(2, 'y'), AddNode(9, 'j'), AddLink(9, 5)))
      }
    }
  }
}
