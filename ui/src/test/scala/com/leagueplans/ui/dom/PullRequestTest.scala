package com.leagueplans.ui.dom

import io.circe.parser.decode
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PullRequestTest extends AnyFreeSpec with Matchers {
  private val pullRequest = PullRequest(592, "9c78316b7fcb31fd5d9b7daaa50064326c43e025")

  "PullRequest" - {
    "is read from the file that the Preview workflow publishes" in {
      decode[PullRequest](
        """{"number":592,"commit":"9c78316b7fcb31fd5d9b7daaa50064326c43e025","base":"main","baseCommit":"978e06eedada77bb674df8d236a22b0e65d8737f"}"""
      ) shouldBe Right(pullRequest)
    }

    "comes first in the page's title" in {
      pullRequest.titled("OSRS Route Planner") shouldBe "#592 · 9c78316b7 · OSRS Route Planner"
    }
  }
}
