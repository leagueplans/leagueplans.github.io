package com.leagueplans.ui.storage.model

import com.leagueplans.ui.model.plan.{Completion, Step}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class CompletionUpdateTest extends AnyFreeSpec with Matchers {
  "CompletionUpdate" - {
    "changes only the steps it names" in {
      val List(a, b, c) = List("a", "b", "c").map(Step.ID.fromString): @unchecked
      val update = CompletionUpdate(ticked = Set(c), unticked = Set(a))
      update.applyTo(Completion(Set(a, b))) shouldEqual Completion(Set(b, c))
      update.applyTo(Completion.none) shouldEqual Completion(Set(c))
    }
  }
}
