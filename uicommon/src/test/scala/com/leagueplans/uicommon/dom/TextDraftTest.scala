package com.leagueplans.uicommon.dom

import com.raquo.airstream.core.Observer
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Using

final class TextDraftTest extends AnyFreeSpec with Matchers {
  private final class Page(using owner: ManualOwner) {
    val saved: mutable.ListBuffer[Int] = mutable.ListBuffer.empty
    val draft: TextDraft[Int] =
      TextDraft(_.toString, (original, text) => text.toIntOption.toRight(s"$text isn't a number, unlike $original"), Observer(saved += _))

    private val editing = draft.isEditing.observe
    private val status = draft.status.observe
    def isEditing: Boolean = editing.now()
    def problem: Option[String] = status.now().flatMap(_.left.toOption)
    def value: Option[Int] = status.now().flatMap(_.toOption)
  }

  /** Runs with 5 being edited */
  private def test(f: Page => Assertion): Assertion =
    Using(new ManualOwner) { owner =>
      val page = Page(using owner)
      page.draft.start.onNext(5)
      f(page)
    }(using _.killSubscriptions()).get

  "TextDraft" - {
    "starts from the value's text, and saves nothing until it's told to" in test { page =>
      page.value shouldBe Some(5)
      page.draft.setText.onNext("6")
      page.value shouldBe Some(6)
      page.isEditing shouldBe true
      page.saved shouldBe empty
    }

    "keeps what's typed if it's asked to start again" in test { page =>
      page.draft.setText.onNext("6")
      page.draft.start.onNext(7)
      page.value shouldBe Some(6)
    }

    "Enter" - {
      "saves text that can be read" in test { page =>
        page.draft.setText.onNext("6")
        page.draft.saveIfValid()
        (page.saved.toList, page.isEditing) shouldBe (List(6), false)
      }

      "keeps the box open for text that can't, saying why" in test { page =>
        page.draft.setText.onNext("6")
        page.draft.setText.onNext("six")
        page.draft.saveIfValid()
        (page.saved.toList, page.isEditing) shouldBe (List.empty, true)
        page.problem shouldBe Some("six isn't a number, unlike 5")
      }
    }

    "leaving the box saves text that can be read, and drops text that can't" in {
      List("6" -> List(6), "six" -> List.empty).foreach((text, saved) =>
        test { page =>
          page.draft.setText.onNext(text)
          page.draft.finish(save = true)
          (page.saved.toList, page.isEditing) shouldBe (saved, false)
        }
      )
      succeed
    }

    "Escape saves nothing" in test { page =>
      page.draft.setText.onNext("6")
      page.draft.finish(save = false)
      (page.saved.toList, page.isEditing) shouldBe (List.empty, false)
    }

    "saves only once, as the box is also left when it closes" in test { page =>
      page.draft.saveIfValid()
      page.draft.finish(save = true)
      page.saved.toList shouldBe List(5)
    }

    "ignores text once it's closed" in test { page =>
      page.draft.finish(save = false)
      page.draft.setText.onNext("6")
      page.isEditing shouldBe false
    }
  }
}
