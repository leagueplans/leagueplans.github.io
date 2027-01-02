package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask
import io.circe.parser.decode
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class TaskFileTest extends AnyFreeSpec with Matchers with EitherValues {
  private val tasks = List(LeagueTask(id = 1, name = "Defeat a Goblin", description = "Defeat a Goblin."))

  private val unknownArea =
    decode[List[LeagueTask]](
      """[{"id":1,"name":"","description":"","leagues6Props":{"tier":"Easy","area":"Atlantis"}}]"""
    ).left.value

  "TaskFile" - {
    "a file that can't be read is reported, with the reason" in {
      val file = TaskFile.none.failed(unknownArea)
      file.tasks shouldBe None
      file.problem.getOrElse("") should (include("No tasks have been loaded") and include("Atlantis"))
    }

    "a file that can't be read leaves the tasks from the one before in use, and says so" in {
      val file = TaskFile.none.read(tasks).failed(unknownArea)
      file.tasks shouldBe Some(tasks)
      file.problem.getOrElse("") should include("still in use")
    }

    "reading another file clears the problem" in {
      TaskFile.none.failed(unknownArea).read(tasks) shouldBe TaskFile(Some(tasks), error = None)
    }
  }
}
