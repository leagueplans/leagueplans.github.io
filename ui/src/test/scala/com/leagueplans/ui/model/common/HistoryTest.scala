package com.leagueplans.ui.model.common

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class HistoryTest extends AnyFreeSpec with Matchers {
  private final case class Change(id: Int, weight: Int = 20) extends History.Change

  private def recordAll(changes: Seq[Change], maxChanges: Int = 200, maxWeight: Int = Int.MaxValue): History[Change] =
    changes.foldLeft(History.empty[Change](maxChanges, maxWeight))(_.record(_))

  private val List(first, second, third) = List(1, 2, 3).map(Change(_)): @unchecked
  private val history = recordAll(List(first, second))

  "History" - {
    "gives changes back in the opposite order to how they were made" in {
      history.undoStack shouldEqual List(second, first)
      history.undone.undone.redoStack shouldEqual List(first, second)
      history.undone.undone.redone.redone shouldEqual history
    }

    "clears the redo stack when a new change is recorded" in {
      val edited = history.undone.record(third)
      edited.undoStack shouldEqual List(third, first)
      edited.redoStack shouldBe empty
    }

    "leaves out a change that can't be undone or redone, but keeps the rest" in {
      history.withoutNextUndo shouldEqual recordAll(List(first))
      val undone = history.undone.undone.withoutNextRedo
      (undone.undoStack, undone.redoStack) shouldEqual (List.empty, List(second))
    }

    "stays empty when there's nothing to undo or redo" in {
      val empty = recordAll(List.empty)
      List(empty.undone, empty.redone, empty.withoutNextUndo, empty.withoutNextRedo).foreach(_ shouldEqual empty)
    }

    "drops the oldest changes past the limit" in {
      recordAll((0 until 205).map(Change(_))).undoStack.map(_.id) shouldEqual (5 until 205).reverse
    }

    "drops the oldest changes past the weight limit" in {
      recordAll((0 until 10).map(Change(_)), maxWeight = 100).undoStack.map(_.id) shouldEqual (5 until 10).reverse
    }

    "keeps the most recent change, however heavy" in {
      recordAll(List(first, Change(2, weight = 50)), maxWeight = 1).undoStack shouldEqual List(Change(2, weight = 50))
    }
  }
}
