package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.storage.local.PlanLocalStorage
import com.leagueplans.ui.storage.model.PlanID
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.scalajs.js

final class MapIntroTest extends AnyFreeSpec with Matchers {
  private val planStorage = PlanLocalStorage(PlanID.fromString("3f0c2a"))

  /** Tests run without local storage, so this stands one in for the browser's while `f` runs */
  private def withLocalStorage[T](f: => T): T = {
    val entries = mutable.Map.empty[String, String]
    val storage = js.Dynamic.literal(
      getItem = ((key: String) => entries.get(key).orNull): js.Function1[String, String],
      setItem = ((key: String, value: String) => entries(key) = value): js.Function2[String, String, Unit]
    )
    val global = js.Dynamic.global.globalThis
    global.updateDynamic("window")(js.Dynamic.literal(localStorage = storage))
    try f
    finally js.special.delete(global, "window")
  }

  "MapIntro" - {
    "stays dismissed the next time the plan is opened" in withLocalStorage {
      val first = MapIntro.Dismissal(planStorage)
      first.isDismissed.now() shouldBe false
      first.dismiss()
      first.isDismissed.now() shouldBe true
      MapIntro.Dismissal(planStorage).isDismissed.now() shouldBe true
    }

    "is still there for other plans once it's dismissed for one" in withLocalStorage {
      MapIntro.Dismissal(planStorage).dismiss()
      val other = PlanLocalStorage(PlanID.fromString("9b41de"))
      MapIntro.Dismissal(other).isDismissed.now() shouldBe false
    }

    "can still be dismissed when the browser won't store it" in {
      val dismissal = MapIntro.Dismissal(planStorage)
      dismissal.dismiss()
      dismissal.isDismissed.now() shouldBe true
    }
  }
}
