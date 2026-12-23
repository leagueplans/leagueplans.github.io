package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask

object TaskFile {
  val none: TaskFile = TaskFile(tasks = None, error = None)
}

/** What's come of the files chosen for one of the inputs.
  *
  * @param tasks the tasks in the last file that could be read
  * @param error why the last file chosen couldn't be read, if it couldn't
  */
final case class TaskFile(tasks: Option[List[LeagueTask]], error: Option[String]) {
  def read(tasks: List[LeagueTask]): TaskFile =
    TaskFile(Some(tasks), error = None)

  /** Keeps the tasks from the file before, as decisions may have been made about them */
  def failed(cause: Throwable): TaskFile =
    copy(error = Some(cause.getMessage))

  def problem: Option[String] =
    error.map { reason =>
      val consequence =
        if (tasks.isEmpty) "No tasks have been loaded from it."
        else "The tasks from the file before it are still in use."
      s"That file couldn't be read. $consequence $reason"
    }
}
