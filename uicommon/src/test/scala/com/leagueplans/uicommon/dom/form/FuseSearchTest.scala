package com.leagueplans.uicommon.dom.form

import com.leagueplans.uicommon.wrappers.fusejs.Fuse
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class FuseSearchTest extends AnyFreeSpec with Matchers {
  private val goblins = "Recipe for Disaster/Freeing the Goblin generals"
  private val mantaRay = "Catch a manta ray in the Fishing Trawler and cook it in Port Khazard."
  private val sharks = "Fish and cook 5 sharks in Catherby using the Cooking gauntlets."
  private val orb = "Charge a water orb."

  private val fuse = Fuse(
    List(goblins, mantaRay, sharks, orb).map(text => Map("text" -> text)),
    FuseSearch.textOptions("text")
  )

  private def search(query: String): List[String] =
    fuse.search(query).map(_("text"))

  "FuseSearch" - {
    "textOptions" - {
      "finds words however far into the text they are" in {
        search("goblin") shouldEqual List(goblins)
        search("khazard") shouldEqual List(mantaRay)
      }

      "forgives a typo" in {
        search("sharkk") shouldEqual List(sharks)
        search("gobln") shouldEqual List(goblins)
      }

      "leaves out what's only vaguely like the search" in {
        search("shark") shouldEqual List(sharks)
      }
    }
  }
}
