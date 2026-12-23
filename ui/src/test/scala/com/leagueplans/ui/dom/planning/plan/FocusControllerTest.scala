package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import com.raquo.airstream.core.Observer
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Using

final class FocusControllerTest extends AnyFreeSpec with Matchers {
  private val stepA = Step("a")
  private val stepB = Step("b")
  private val stepC = Step("c")
  private val stepD = Step("d")
  private val stepE = Step("e")
  private val stepF = Step("f")

  //  A
  //  ├ B
  //  │ └ C
  //  └ D
  //  E
  //  └ F
  private val plan: Forest[Step.ID, Step] =
    Forest.from(
      List(stepA, stepB, stepC, stepD, stepE, stepF).map(step => step.id -> step).toMap,
      Map(stepA.id -> List(stepB.id, stepD.id), stepB.id -> List(stepC.id), stepE.id -> List(stepF.id)),
      List(stepA.id, stepE.id)
    )

  /** Checks where the focus goes from each step, or from nowhere */
  private def test(move: FocusController => Unit)(expected: (Option[Step], Option[Step])*): Assertion = {
    expected.foreach { (from, to) =>
      Using(new ManualOwner) { owner =>
        val forester = Forester(plan, Observer.empty)
        forester.signal.foreach(_ => ())(using owner)
        val (focus, controller) = FocusController(forester)
        focus.foreach(_ => ())(using owner)

        from.foreach(step => controller.set(step.id))
        move(controller)
        withClue(s"From ${from.map(_.description)}:")(
          focus.now().flatMap(plan.get).map(_.description) shouldEqual to.map(_.description)
        )
      }(using _.killSubscriptions()).get
    }
    succeed
  }

  "FocusController" - {
    "toggle focuses a step, or clears the focus if it was already there" in test(_.toggle(stepB.id))(
      None -> Some(stepB),
      Some(stepA) -> Some(stepB),
      Some(stepB) -> None
    )

    "next" - {
      "goes down the plan, and back to the top from the end" in test(_.next(ignoreChildren = false))(
        None -> Some(stepA),
        Some(stepA) -> Some(stepB),
        Some(stepB) -> Some(stepC),
        Some(stepC) -> Some(stepD),
        Some(stepD) -> Some(stepE),
        Some(stepF) -> Some(stepA)
      )

      "can skip substeps" in test(_.next(ignoreChildren = true))(
        Some(stepA) -> Some(stepE),
        Some(stepB) -> Some(stepD),
        Some(stepD) -> Some(stepE),
        Some(stepE) -> Some(stepA)
      )
    }

    "previous" - {
      "goes up the plan, and to the end from the top" in test(_.previous(ignoreChildren = false))(
        None -> Some(stepF),
        Some(stepF) -> Some(stepE),
        Some(stepE) -> Some(stepD),
        Some(stepD) -> Some(stepC),
        Some(stepC) -> Some(stepB),
        Some(stepA) -> Some(stepF)
      )

      "can skip substeps" in test(_.previous(ignoreChildren = true))(
        None -> Some(stepE),
        Some(stepE) -> Some(stepA),
        Some(stepD) -> Some(stepB),
        Some(stepB) -> Some(stepA),
        Some(stepA) -> Some(stepE)
      )
    }

    "firstChild goes to the first substep, and stays put without one" in test(_.firstChild())(
      None -> Some(stepA),
      Some(stepA) -> Some(stepB),
      Some(stepC) -> Some(stepC)
    )

    "parent goes to the parent, and stays put at the top level" in test(_.parent())(
      None -> None,
      Some(stepC) -> Some(stepB),
      Some(stepA) -> Some(stepA)
    )

    "moveOutOf" - {
      "goes to the next step that isn't inside the one being left" in {
        test(_.moveOutOf(stepB.id))(Some(stepB) -> Some(stepD), Some(stepC) -> Some(stepD))
        test(_.moveOutOf(stepD.id))(Some(stepD) -> Some(stepE))
      }

      "goes to the step before if there's none after" in {
        test(_.moveOutOf(stepE.id))(Some(stepE) -> Some(stepD), Some(stepF) -> Some(stepD))
        test(_.moveOutOf(stepF.id))(Some(stepF) -> Some(stepE))
      }

      "leaves the focus alone if it's elsewhere" in test(_.moveOutOf(stepB.id))(
        None -> None,
        Some(stepA) -> Some(stepA),
        Some(stepE) -> Some(stepE)
      )
    }
  }
}
