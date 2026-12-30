package com.leagueplans.ui.dom

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class EnvironmentTest extends AnyFreeSpec with Matchers {
  "Environment" - {
    "is local when served from this machine" in {
      Environment.of("localhost") shouldBe Environment.Local
    }

    "is a preview at a pull request's address" in {
      Environment.of("pr-592.dev.leagueplans.com") shouldBe Environment.Preview
    }

    "is live anywhere else" in {
      List("www.leagueplans.com", "leagueplans.com", "dev.leagueplans.com.example.com", "leagueplans.github.io")
        .map(Environment.of).distinct shouldBe List(Environment.Live)
    }
  }
}
