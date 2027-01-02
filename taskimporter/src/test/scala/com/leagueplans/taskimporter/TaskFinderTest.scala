package com.leagueplans.taskimporter

import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.Var
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Using

final class TaskFinderTest extends AnyFreeSpec with Matchers {
  "TaskFinder" - {
    "the task offered for merging" - {
      def test(f: (Var[Option[String]], Var[Option[String]], mutable.ListBuffer[Option[String]]) => Assertion): Assertion =
        Using(new ManualOwner) { owner =>
          val (byName, byDescription) = (Var(Option.empty[String]), Var(Option.empty[String]))
          val offered = mutable.ListBuffer.empty[Option[String]]
          TaskFinder.latestChoice(byName.signal, byDescription.signal).foreach(offered += _)(using owner)
          f(byName, byDescription, offered)
        }(using _.killSubscriptions()).get

      "is the one chosen last, in either search" in test { (byName, byDescription, offered) =>
        byName.set(Some("a"))
        byDescription.set(Some("b"))
        byName.set(Some("c"))
        offered.toList shouldBe List(Some("a"), Some("b"), Some("c"))
      }

      "is the other search's once one finds nothing" in test { (byName, byDescription, offered) =>
        byName.set(Some("a"))
        byDescription.set(Some("b"))
        byDescription.set(None)
        offered.last shouldBe Some("a")
      }

      "is nothing once neither finds anything" in test { (byName, _, offered) =>
        byName.set(Some("a"))
        byName.set(None)
        offered.last shouldBe None
      }
    }
  }
}
