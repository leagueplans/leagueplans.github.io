package com.leagueplans.uicommon.dom

import com.leagueplans.uicommon.dom.DragSortableList.Dragging
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DragSortableListTest extends AnyFreeSpec with Matchers {
  private val order = List("a", "b", "c", "d")

  "DragSortableList" - {
    "moves an item into the gap it's dropped in, counting the gaps before it's taken out" in {
      (0 to 4).map(DragSortableList.move(order, from = 1, _)) shouldBe List(
        List("b", "a", "c", "d"),
        order,
        order,
        List("a", "c", "b", "d"),
        List("a", "c", "d", "b")
      )
    }

    "only marks a gap that would move the item" in {
      (0 to 4).map(slot => Dragging(from = 1, Some(slot)).visibleSlot) shouldBe List(Some(0), None, None, Some(3), Some(4))
      Dragging(from = 1, slot = None).visibleSlot shouldBe None
    }
  }
}
