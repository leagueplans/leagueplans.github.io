package com.leagueplans.shareworker

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PreviewPageTest extends AnyFreeSpec with Matchers {
  private def page(name: String): String =
    PreviewPage(name, "https://site/?share=coal.cake.cat.bowl")

  "PreviewPage" - {
    "should name the plan, and lead to the app" in {
      page("My route") should include("""<meta property="og:title" content="OSRS plan: My route">""")
      page("My route") should include("""content="0; url=https://site/?share=coal.cake.cat.bowl"""")
    }

    "shouldn't let a plan's name add anything to the page" in {
      val name = """"><script>alert('hi')</script>&"""
      page(name) should include("OSRS plan: &quot;&gt;&lt;script&gt;alert(&#39;hi&#39;)&lt;/script&gt;&amp;")
      page(name) shouldNot include("<script>")
    }

    "should shorten a long name, without splitting a character" in {
      page("a" * 80) should include("OSRS plan: " + "a" * 80 + "<")
      page("😀" * 81) should include("OSRS plan: " + "😀" * 79 + "…<")
    }
  }
}
