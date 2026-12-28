package com.leagueplans.ui.dom.planning.details

import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.{Val, Var}
import com.raquo.laminar.api.L
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Using

final class RowListTest extends AnyFreeSpec with Matchers {
  "RowList" - {
    "a row's content while it's being edited" - {
      def test(f: (Var[Boolean], Var[Int], Var[String], mutable.ListBuffer[String]) => Assertion): Assertion =
        Using(new ManualOwner) { owner =>
          val (isHeld, value, content) = (Var(false), Var(1), Var("first"))
          val seen = mutable.ListBuffer.empty[String]
          RowList.heldWhile(isHeld.signal, value.signal, content.signal).foreach(seen += _)(using owner)
          f(isHeld, value, content, seen)
        }(using _.killSubscriptions()).get

      "changes as usual when nothing's being typed" in test { (_, _, content, seen) =>
        content.set("second")
        seen.toList shouldBe List("first", "second")
      }

      "stays as it was, then catches up" in test { (isHeld, _, content, seen) =>
        isHeld.set(true)
        content.set("second")
        content.set("third")
        seen.toList shouldBe List("first")
        isHeld.set(false)
        seen.toList shouldBe List("first", "third")
      }

      "isn't built again if nothing changed meanwhile" in test { (isHeld, _, _, seen) =>
        isHeld.set(true)
        isHeld.set(false)
        seen.toList shouldBe List("first")
      }

      "changes if the value does, as saving over the old one would undo that" in test { (isHeld, value, content, seen) =>
        isHeld.set(true)
        Var.set(value -> 2, content -> "second")
        seen.toList shouldBe List("first", "second")
      }
    }

    "a row's detail is only drawn again when it would read differently" in {
      // Each has an icon of its own, so no two are equal
      def content(detail: String): RowContent[Int] = RowContent(() => L.emptyNode, "Gain xp", detail)

      Using(new ManualOwner) { owner =>
        val shown = Var(content("10 × 25 xp each"))
        val seen = mutable.ListBuffer.empty[String]
        RowList.detailContent(Val(false), Val(1), shown.signal).foreach(seen += _.detail)(using owner)
        shown.set(content("10 × 25 xp each"))
        seen.toList shouldBe List("10 × 25 xp each")
        shown.set(content("10 × 30 xp each"))
        seen.toList shouldBe List("10 × 25 xp each", "10 × 30 xp each")
      }(using _.killSubscriptions()).get
    }
  }
}
