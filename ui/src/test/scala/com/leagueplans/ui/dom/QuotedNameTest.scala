package com.leagueplans.ui.dom

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class QuotedNameTest extends AnyFreeSpec with Matchers {
  "QuotedName" - {
    "gives all of a name of up to 60 characters" in {
      QuotedName("Zulrah rush") shouldEqual "“Zulrah rush”"
      QuotedName("a" * 60) shouldEqual s"“${"a" * 60}”"
    }

    "cuts a longer name to 60 characters" in {
      QuotedName("a" * 61) shouldEqual s"“${"a" * 60}…”"
    }

    "leaves no space before the ellipsis" in {
      QuotedName(s"${"a" * 59} bcd") shouldEqual s"“${"a" * 59}…”"
    }

    "gives only the first line" in {
      QuotedName("Get a bucket\nThen fill it") shouldEqual "“Get a bucket…”"
    }
  }
}
