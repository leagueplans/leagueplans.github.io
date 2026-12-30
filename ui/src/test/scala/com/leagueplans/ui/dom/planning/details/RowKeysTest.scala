package com.leagueplans.ui.dom.planning.details

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RowKeysTest extends AnyFreeSpec with Matchers {
  private def keysOf(keys: RowKeys[String], values: String*): List[Int] =
    keys.of(values.toList).map(_.key)

  "RowKeys" - {
    "gives every value a key of its own, equal ones included" in {
      val keyed = RowKeys[String]().of(List("a", "b", "a"))
      keyed.map(_.value) shouldBe List("a", "b", "a")
      keyed.map(_.key).distinct should have size 3
    }

    "keeps each value's key as the others are moved, added, or removed" in {
      val keys = RowKeys[String]()
      val List(a, b, c) = keysOf(keys, "a", "b", "c"): @unchecked
      keysOf(keys, "c", "a", "b") shouldBe List(c, a, b)
      keysOf(keys, "c", "b") shouldBe List(c, b)
      val List(first, added, last) = keysOf(keys, "c", "d", "b"): @unchecked
      (first, last) shouldBe (c, b)
      List(a, b, c) should not contain added
    }

    "keeps the key of a row that's edited" in {
      val keys = RowKeys[String]()
      val before = keysOf(keys, "a", "b", "c")
      keys.willReplace(1, "d")
      keysOf(keys, "a", "d", "c") shouldBe before
    }

    "keeps the keys in order when an edit makes two values equal" in {
      val keys = RowKeys[String]()
      val before = keysOf(keys, "a", "b")
      keys.willReplace(0, "b")
      keysOf(keys, "b", "b") shouldBe before
    }

    "keeps the key of an edited row when the edit takes another out of the list" in {
      val keys = RowKeys[String]()
      val List(_, b, c) = keysOf(keys, "a", "b", "c"): @unchecked
      keys.willReplace(2, "d")
      keysOf(keys, "b", "d") shouldBe List(b, c)
    }

    "gives a new key to a value that changes any other way" - {
      "with no edit" in {
        val keys = RowKeys[String]()
        val List(a, b) = keysOf(keys, "a", "b"): @unchecked
        val List(changed, same) = keysOf(keys, "c", "b"): @unchecked
        changed should not be a
        same shouldBe b
      }

      "as when an edit is undone" in {
        val keys = RowKeys[String]()
        val before = keysOf(keys, "a")
        keys.willReplace(0, "b")
        keysOf(keys, "b") shouldBe before
        keysOf(keys, "a") should not be before
      }

      "as when an edit is merged into another row" in {
        val keys = RowKeys[String]()
        val before = keysOf(keys, "a", "b")
        keys.willReplace(1, "a")
        before should not contain keysOf(keys, "a+a").head
      }
    }
  }
}
