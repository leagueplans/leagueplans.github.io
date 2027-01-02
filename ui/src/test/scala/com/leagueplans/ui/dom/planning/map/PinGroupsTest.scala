package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.PinGroups.{Group, Pin}
import com.leagueplans.ui.model.plan.WorldPoint
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PinGroupsTest extends AnyFreeSpec with Matchers {
  private def pin(name: String, x: Int, y: Int, view: Int = 0): Pin[String] =
    Pin(name, view, WorldPoint(x, y, plane = 0))

  "PinGroups" - {
    "merges pins that would overlap, in the middle of them" in {
      val (a, b, c) = (pin("a", 0, 0), pin("b", 10, 0), pin("c", 100, 0))
      PinGroups(List(a, b, c), pxPerTile = 1) shouldBe Vector(Group(5.5, 0.5, Vector(a, b)), Group(100.5, 0.5, Vector(c)))
    }

    "splits them up when zoomed in" in {
      PinGroups(List(pin("a", 0, 0), pin("b", 10, 0)), pxPerTile = 2) should have size 2
    }

    "keeps pins on the same tile together at any zoom" in {
      PinGroups(List(pin("a", 5, 5), pin("b", 5, 5)), pxPerTile = 32) should have size 1
    }

    "counts the pins on each view, in the views' order" in {
      val pins = List(pin("a", 0, 0, view = 7), pin("b", 0, 0), pin("c", 0, 0, view = 7), pin("d", 0, 0, view = 9))
      PinGroups.counts(pins, views = List(0, 3, 7)) shouldBe List(0 -> 1, 7 -> 2, 9 -> 1)
    }
  }
}
