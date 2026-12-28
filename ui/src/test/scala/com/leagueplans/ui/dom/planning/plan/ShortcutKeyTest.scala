package com.leagueplans.ui.dom.planning.plan

import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class ShortcutKeyTest extends AnyFreeSpec with Matchers {
  private def test(key: String, code: String, expected: String): Assertion =
    withClue(s"$key at $code: ")(ShortcutKey(key, code) shouldBe expected)

  "ShortcutKey" - {
    "ignores the case of a letter" in {
      test("c", "KeyC", expected = "c")
      test("C", "KeyC", expected = "c")
    }

    "goes by the letter on layouts that move the Latin letters" in {
      test("z", "KeyW", expected = "z") // AZERTY
      test("w", "KeyZ", expected = "w")
      test("c", "KeyI", expected = "c") // Dvorak
      test("z", "KeyY", expected = "z") // QWERTZ
    }

    "doesn't go by the place of a key with an accented Latin letter" in {
      test("à", "KeyZ", expected = "à") // Bépo
    }

    "doesn't go by the place of a key with a symbol" in {
      test(",", "KeyM", expected = ",") // AZERTY
      test(".", "KeyV", expected = ".") // Bépo
    }

    "goes by the place of the key for other alphabets" in {
      test("с", "KeyC", expected = "c") // Russian
      test("С", "KeyC", expected = "c")
      test("я", "KeyZ", expected = "z")
      test("ψ", "KeyC", expected = "c") // Greek
      test("ב", "KeyC", expected = "c") // Hebrew
      test("ؤ", "KeyC", expected = "c") // Arabic
      test("แ", "KeyC", expected = "c") // Thai
    }

    "goes by the place of a key that types a mark" in {
      test("\u0e31", "KeyY", expected = "y") // Thai
      test("\u094d", "KeyD", expected = "d") // Hindi
    }

    "leaves a letter that isn't on a letter key" in {
      test("ж", "Semicolon", expected = "ж")
    }

    "keeps the names of other keys" in {
      test("Delete", "Delete", expected = "Delete")
      test("Backspace", "Backspace", expected = "Backspace")
      test("Dead", "KeyN", expected = "Dead")
      test("Process", "KeyN", expected = "Process")
    }
  }
}
