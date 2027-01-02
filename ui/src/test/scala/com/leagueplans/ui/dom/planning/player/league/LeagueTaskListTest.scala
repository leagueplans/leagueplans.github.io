package com.leagueplans.ui.dom.planning.player.league

import com.leagueplans.common.model.*
import com.leagueplans.common.model.ShatteredRelicsTaskProperties.Category
import com.leagueplans.ui.dom.planning.player.task.TaskDetailsTab.Progress
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.mode.*
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class LeagueTaskListTest extends AnyFreeSpec with Matchers {
  import LeagueTaskArea.{Asgarnia, Desert, Global, Kandarin}
  import LeagueTaskTier.*

  private val none = LeagueTask(0, "None", "In no league")
  private val one = none.copy(id = 1, leagues1Props = Some(Easy))
  private val two = none.copy(id = 2, leagues2Props = Some(TrailblazerTaskProperties(Easy, Global)))
  private val three = none.copy(id = 3, leagues3Props = Some(ShatteredRelicsTaskProperties(Easy, Category.Quest)))
  private val four = none.copy(id = 4, leagues4Props = Some(TrailblazerTaskProperties(Easy, Global)))
  private val five = none.copy(id = 5, leagues5Props = Some(TrailblazerTaskProperties(Easy, Global)))
  private val six = none.copy(id = 6, leagues6Props = Some(TrailblazerTaskProperties(Easy, Global)))
  /** In every league, with something different in each */
  private val every = LeagueTask(
    7, "Every", "In every league",
    Some(Easy),
    Some(TrailblazerTaskProperties(Medium, Asgarnia)),
    Some(ShatteredRelicsTaskProperties(Beginner, Category.Combat)),
    Some(TrailblazerTaskProperties(Hard, Desert)),
    Some(TrailblazerTaskProperties(Elite, Kandarin)),
    Some(TrailblazerTaskProperties(Master, Global))
  )
  private val tasks = List(none, one, two, three, four, five, six, every)

  private def shown(
    league: Option[Mode.League],
    tier: Option[LeagueTaskTier] = None,
    area: Option[LeagueTaskArea] = None,
    category: Option[Category] = None
  ): List[Int] =
    tasks.filter(LeagueTaskList.combine(league, tier, area, category)).map(_.id)

  "LeagueTaskList" - {
    "filtering by league" - {
      def test(league: Mode.League, own: LeagueTask, tier: LeagueTaskTier): Assertion = {
        shown(Some(league)) shouldEqual List(own.id, every.id)
        shown(Some(league), tier = Some(Easy)) shouldEqual (if (tier == Easy) List(own.id, every.id) else List(own.id))
        shown(Some(league), tier = Some(tier)) should contain(every.id)
        LeagueTaskTier.values.filterNot(t => t == tier || t == Easy).foreach(other =>
          shown(Some(league), tier = Some(other)) shouldEqual List.empty
        )
        succeed
      }

      "Leagues I" in test(LeaguesI, one, Easy)
      "Leagues II" in test(LeaguesII, two, Medium)
      "Leagues III" in test(LeaguesIII, three, Beginner)
      "Leagues IV" in test(LeaguesIV, four, Hard)
      "Leagues V" in test(LeaguesV, five, Elite)
      "Leagues VI" in test(LeaguesVI, six, Master)
    }

    "filtering a league by area" - {
      def test(league: Mode.League, own: LeagueTask, area: LeagueTaskArea): Assertion = {
        shown(Some(league), area = Some(Global)) shouldEqual (if (area == Global) List(own.id, every.id) else List(own.id))
        shown(Some(league), area = Some(area)) should contain(every.id)
        shown(Some(league), area = Some(LeagueTaskArea.Morytania)) shouldEqual List.empty
      }

      "Leagues II" in test(LeaguesII, two, Asgarnia)
      "Leagues IV" in test(LeaguesIV, four, Desert)
      "Leagues V" in test(LeaguesV, five, Kandarin)
      "Leagues VI" in test(LeaguesVI, six, Global)

      "does nothing in leagues whose tasks have no area" in {
        shown(Some(LeaguesI), area = Some(Desert)) shouldEqual List(one.id, every.id)
        shown(Some(LeaguesIII), area = Some(Desert)) shouldEqual List(three.id, every.id)
      }
    }

    "filtering a league by category only counts for Leagues III" in {
      shown(Some(LeaguesIII), category = Some(Category.Combat)) shouldEqual List(every.id)
      shown(Some(LeaguesIII), category = Some(Category.Quest)) shouldEqual List(three.id)
      shown(Some(LeaguesIII), category = Some(Category.Clues)) shouldEqual List.empty
      Mode.League.all.filterNot(_ == LeaguesIII).foreach(league =>
        shown(Some(league), category = Some(Category.Clues)) shouldEqual shown(Some(league))
      )
    }

    "showing any league" - {
      "shows every task, even one in no league" in {
        shown(None) shouldEqual tasks.map(_.id)
      }

      "matches the tier in any league" in {
        LeagueTaskTier.values.toList.map(tier => tier -> shown(None, tier = Some(tier))).toMap shouldEqual Map(
          Beginner -> List(7), Easy -> List(1, 2, 3, 4, 5, 6, 7), Medium -> List(7), Hard -> List(7), Elite -> List(7), Master -> List(7)
        )
      }

      "matches the area in any league" in {
        shown(None, area = Some(Global)) shouldEqual List(2, 4, 5, 6, 7)
        List(Asgarnia, Desert, Kandarin).foreach(area => shown(None, area = Some(area)) shouldEqual List(7))
        shown(None, area = Some(LeagueTaskArea.Morytania)) shouldEqual List.empty
      }

      "can take the tier and the area from different leagues" in {
        shown(None, tier = Some(Easy), area = Some(Desert)) shouldEqual List(7)
        shown(None, tier = Some(Beginner), area = Some(Asgarnia), category = Some(Category.Combat)) shouldEqual List(7)
      }

      "matches the category" in {
        shown(None, category = Some(Category.Quest)) shouldEqual List(3)
      }
    }

    "listing tasks" - {
      val cache = Cache(Set.empty, Set.empty, Set.empty, tasks.toSet, Set.empty)
      def listed(
        league: Option[Mode.League] = None,
        progress: Option[Progress] = None,
        search: Option[List[LeagueTask]] = None
      ): List[Int] =
        LeagueTaskList.enumerateTasks(cache, Set(1, 7), league, None, progress, None, None, search).map(_.id)

      "goes by ID" in {
        listed() shouldEqual tasks.map(_.id)
      }

      "keeps the order of a search's results" in {
        listed(search = Some(List(five, one, three))) shouldEqual List(5, 1, 3)
      }

      "filters by progress" in {
        listed(progress = Some(Progress.Complete)) shouldEqual List(1, 7)
        listed(progress = Some(Progress.Incomplete)) shouldEqual List(0, 2, 3, 4, 5, 6)
      }

      "filters a search's results by league and progress together" in {
        listed(Some(LeaguesI), Some(Progress.Complete), search = Some(List(every, two, one))) shouldEqual List(7, 1)
        listed(Some(LeaguesII), Some(Progress.Incomplete), search = Some(List(every, two, one))) shouldEqual List(2)
      }
    }
  }
}
