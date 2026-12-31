package com.leagueplans.shareworker

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShareIDTest extends AnyFreeSpec with Matchers {
  "ShareID" - {
    "random" - {
      "should give IDs that can be read back" in
        (1 to 1000).foreach { _ =>
          val id = ShareID.random()
          ShareID.from(id) shouldEqual Some(id)
        }

      "should give a different ID each time" in {
        List.fill(1000)(ShareID.random(): String).distinct should have size 1000
      }
    }

    "from" - {
      "should accept" - {
        List("blood-rune.dusty-lamp.curry-leaf.jester-cape", "coal.cake.unlisted.cat")
          .foreach(raw => raw in { ShareID.from(raw) shouldEqual Some(raw) })
      }

      "should refuse" - {
        List(
          "", "coal", "coal.cake.cat", "coal.cake.cat.bowl.jug", "Coal.cake.cat.bowl", "coal.cake.cat.",
          "coal.cake..cat", "coal.cake.cat.-bowl", "coal.cake.cat.bowl.plan.gz", "../coal.cake.cat.bowl",
          "coal/cake.cat.bowl.jug", "coal.cake.cat.bowl\n", "coal.cake.cat.bowl?a=b", "coal.cake.cat.b%6Fwl"
        ).foreach(raw => s"\"${raw.replace("\n", "\\n")}\"" in { ShareID.from(raw) shouldEqual None })
      }
    }

    "words" - {
      "should all be able to make an ID" in
        ShareWords.all.foreach(word => withClue(word)(ShareID.from(s"$word.coal.cake.cat") shouldBe defined))

      "shouldn't repeat" in { ShareWords.all.distinct shouldEqual ShareWords.all }

      "should be enough to make IDs hard to guess" in { ShareWords.all.size should be >= 2000 }
    }
  }
}
