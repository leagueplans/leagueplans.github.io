package com.leagueplans.uicommon.utils.dom

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class InputMethodTest extends AnyFreeSpec with Matchers {
  private val enter = 13

  "InputMethod" - {
    "is using keys pressed while text is being composed" in {
      InputMethod.isUsing(isComposing = true, keyCode = 229) shouldBe true
      InputMethod.isUsing(isComposing = true, keyCode = enter) shouldBe true
    }

    "is using the key that ends a composition, as Safari sends it" in {
      InputMethod.isUsing(isComposing = false, keyCode = 229) shouldBe true
    }

    "isn't using any other key" in {
      InputMethod.isUsing(isComposing = false, keyCode = enter) shouldBe false
    }
  }
}
