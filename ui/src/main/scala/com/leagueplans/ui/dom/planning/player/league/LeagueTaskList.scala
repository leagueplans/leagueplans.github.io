package com.leagueplans.ui.dom.planning.player.league

import com.leagueplans.common.model.{LeagueTask, LeagueTaskArea, LeagueTaskTier, ShatteredRelicsTaskProperties}
import com.leagueplans.ui.dom.planning.player.task.{TaskDetailsTab, TaskList}
import com.leagueplans.ui.model.plan.Effect.CompleteLeagueTask
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.mode.{LeaguesIII, Mode}
import com.leagueplans.uicommon.dom.ContextMenu
import com.leagueplans.uicommon.utils.HasID
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.nodes.ReactiveHtmlElement
import org.scalajs.dom.html.OList

object LeagueTaskList {
  private given HasID.Aux[LeagueTask, Int] = HasID(_.id)
  
  def apply(
    completedTasksSignal: Signal[Set[Int]],
    cache: Cache,
    effectObserverSignal: Signal[Option[Observer[CompleteLeagueTask]]],
    contextMenu: ContextMenu,
    leagueFilterSignal: Signal[Option[Mode.League]],
    tierFilterSignal: Signal[Option[LeagueTaskTier]],
    progressFilterSignal: Signal[Option[TaskDetailsTab.Progress]],
    areaFilterSignal: Signal[Option[LeagueTaskArea]],
    leagues3CategoryFilterSignal: Signal[Option[ShatteredRelicsTaskProperties.Category]],
    searchFilterSignal: Signal[Option[List[LeagueTask]]]
  ): ReactiveHtmlElement[OList] = {
    val tasksSignal =
      Signal
        .combine(
          completedTasksSignal,
          leagueFilterSignal,
          tierFilterSignal,
          progressFilterSignal,
          areaFilterSignal,
          leagues3CategoryFilterSignal,
          searchFilterSignal
        )
        .map((completedTasks, leagueFilter, tierFilter, progressFilter, areaFilter, leagues3CategoryFilter, searchFilter) =>
          enumerateTasks(
            cache,
            completedTasks,
            leagueFilter,
            tierFilter,
            progressFilter,
            areaFilter,
            leagues3CategoryFilter,
            searchFilter
          )
        )

    TaskList(
      tasksSignal,
      task => LeagueTaskElement(
        task,
        completedTasksSignal.map(_.contains(task.id)),
        effectObserverSignal,
        contextMenu
      )
    )
  }

  private[league] def enumerateTasks(
    cache: Cache,
    completedTasks: Set[Int],
    leagueFilter: Option[Mode.League],
    tierFilter: Option[LeagueTaskTier],
    progressFilter: Option[TaskDetailsTab.Progress],
    areaFilter: Option[LeagueTaskArea],
    leagues3CategoryFilter: Option[ShatteredRelicsTaskProperties.Category],
    searchFilter: Option[List[LeagueTask]]
  ): List[LeagueTask] =
    searchFilter
      .getOrElse(cache.leagueTasks.values.toList.sortBy(_.id))
      .filter { task =>
        combine(leagueFilter, tierFilter, areaFilter, leagues3CategoryFilter)(task) &&
          progressFilter.forall {
            case TaskDetailsTab.Progress.Incomplete => !completedTasks.contains(task.id)
            case TaskDetailsTab.Progress.Complete => completedTasks.contains(task.id)
          }
      }

  private[league] def combine(
    leagueFilter: Option[Mode.League],
    tierFilter: Option[LeagueTaskTier],
    areaFilter: Option[LeagueTaskArea],
    leagues3CategoryFilter: Option[ShatteredRelicsTaskProperties.Category]
  ): LeagueTask => Boolean =
    task => leagueFilter match {
      // The area only counts in leagues whose tasks have one, and the category only in Leagues III
      case Some(league) =>
        league.tierOf(task).exists(tier => tierFilter.forall(_ == tier)) &&
          league.areaOf(task).forall(area => areaFilter.forall(_ == area)) &&
          (league != LeaguesIII || hasCategory(task, leagues3CategoryFilter))

      // Each can match in a different league
      case None =>
        tierFilter.forall(tier => Mode.League.all.exists(_.tierOf(task).contains(tier))) &&
          areaFilter.forall(area => Mode.League.all.exists(_.areaOf(task).contains(area))) &&
          hasCategory(task, leagues3CategoryFilter)
    }

  private def hasCategory(task: LeagueTask, filter: Option[ShatteredRelicsTaskProperties.Category]): Boolean =
    filter.forall(category => task.leagues3Props.exists(_.category == category))
}
