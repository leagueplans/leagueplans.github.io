package com.leagueplans.ui.model.player

import com.leagueplans.common.model.LeagueTask
import io.circe.scalajs.convertJsonToJs
import io.circe.syntax.EncoderOps
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

/** What's the same for items is tested in [[LazyItemsTest]] */
final class LazyDataTest extends AnyFreeSpec with Matchers {
  private val tasks = List(1, 2).map(id => LeagueTask(id, s"Task $id", s"Do task $id"))

  private def lazyTasks(json: List[js.Any] = tasks.map(task => convertJsonToJs(task.asJson))): LazyData[Int, LeagueTask] =
    LazyData(js.Array(json.map(_.asInstanceOf[js.Dynamic])*), UnknownTask.leagueTask)

  "LazyData" - {
    "looks up entries by ID" in {
      lazyTasks().get(2) shouldEqual Some(tasks(1))
      lazyTasks()(1) shouldEqual tasks.head
    }

    "gives what's asked for when an ID has no entry, without listing it" in {
      val map = lazyTasks()
      map(9) shouldEqual UnknownTask.leagueTask(9)
      map.get(9) shouldEqual None
      map.contains(9) shouldBe false
      map.values.toSet shouldEqual tasks.toSet
    }

    "only decodes the entries that are looked up" in {
      val map = lazyTasks(List(convertJsonToJs(tasks.head.asJson), js.Dynamic.literal(id = 2)))
      map(1) shouldEqual tasks.head
      map.contains(2) shouldBe true
      an[Exception] should be thrownBy map(2)
    }
  }
}
