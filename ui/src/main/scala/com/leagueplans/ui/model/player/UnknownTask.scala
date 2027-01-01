package com.leagueplans.ui.model.player

import com.leagueplans.common.model.{GridTile, LeagueTask}
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}

/** Stands in for quests, tasks, and grid tiles that there's no data for, so that a plan which
  * completes one still works. The plan could have been made with newer data than this, such as in
  * another tab.
  *
  * They count as completed, but give no points. Only their names mean anything: the rest is made up,
  * so whatever shows it should check that the task is known first. [[Cache]] gives them to anything
  * that looks a task up by an ID it doesn't have, but never lists them.
  */
object UnknownTask {
  def quest(id: Int): Quest =
    Quest(id, s"Unknown quest #$id", points = 0)

  def diaryTask(id: Int): DiaryTask =
    DiaryTask(id, DiaryRegion.Ardougne, DiaryTier.Easy, s"Unknown diary task #$id")

  def leagueTask(id: Int): LeagueTask = {
    val name = s"Unknown league task #$id"
    LeagueTask(id, name, name)
  }

  def gridTile(id: Int): GridTile =
    GridTile(id, s"Unknown grid tile #$id", row = -1, column = -1)

  /** What's wrong with an effect that completes one */
  def problemWith(effect: Effect, cache: Cache): Option[String] = {
    val unknown = effect match {
      case Effect.CompleteQuest(id) => Option.unless(cache.quests.contains(id))("quest")
      case Effect.CompleteDiaryTask(id) => Option.unless(cache.diaryTasks.contains(id))("diary task")
      case Effect.CompleteLeagueTask(id) => Option.unless(cache.leagueTasks.contains(id))("league task")
      case Effect.CompleteGridTile(id) => Option.unless(cache.gridTiles.contains(id))("grid tile")
      case _: (Effect.GainExp | Effect.GainExpToTarget | Effect.UnlockSkill | Effect.AddItem | Effect.MoveItem |
        Effect.DepositAll | Effect.BuyBankSpace | Effect.BuyFromShop) | Effect.SetBankPin => None
    }
    unknown.map(kind => s"This plan uses a $kind that this version of the planner doesn't know")
  }
}
