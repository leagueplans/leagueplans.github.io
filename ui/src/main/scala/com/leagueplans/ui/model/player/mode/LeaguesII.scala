package com.leagueplans.ui.model.player.mode

import com.leagueplans.common.model.Skill.{Agility, Herblore, Hitpoints, Runecraft}
import com.leagueplans.common.model.{Item, LeagueTask, LeagueTaskArea, LeagueTaskTier, ShopMode, ShopRefresh, Skill}
import com.leagueplans.ui.model.plan.{ExpMultiplier, LeaguePointScoring, Plan}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.{Level, Stats}

object LeaguesII extends Mode.League {
  val name: String = "Leagues II: Trailblazer"
  val key: String = "leagues-2"
  val shopRefresh: ShopRefresh = ShopRefresh.World
  val shopMode: Option[ShopMode] = Some(ShopMode.TrailblazerLeague)

  def tierOf(task: LeagueTask): Option[LeagueTaskTier] =
    task.leagues2Props.map(_.tier)

  def areaOf(task: LeagueTask): Option[LeagueTaskArea] =
    task.leagues2Props.map(_.area)

  val settings: Plan.Settings.Explicit =
    Plan.Settings.Explicit(
      initialPlayer = MainGame.initialPlayer.copy(
        stats = Stats(
          Agility -> Level(10).bound,
          Herblore -> Level(3).bound,
          Hitpoints -> Level(10).bound,
          Runecraft -> Level(5).bound,
        ),
        depositories = MainGame.initialPlayer.depositories + (
          Depository.Kind.Inventory -> Depository(
            MainGame.initialInventory + ((Item.ID(3737), false) -> 1), // Dramen staff
            Depository.Kind.Inventory
          )
        ),
        completedQuests = Set(
          3, // Restless Ghost
          17, // Dragon Slayer
          18, // Druidic Ritual
          19, // Lost City
          40, // Jungle Potion
          42, // Shilo Village
          49, // Dig Site
          55, // Elemental Workshop
          56, // Priest in Peril
          57, // Nature Spirit
          81, // Tears of Guthix
          105, // Fairytale I
          122, // Fairytale II
          152, // Bone Voyage
          202 // Learning the Ropes
        ),
        completedDiaryTasks = Set(
          203, // Travel to Port Sarim via the dock, east of Musa Point
          204, // Travel to Ardougne via the port near Brimhaven
          216, // Charter the Lady of the Waves from south of Cairn Isle to Port Khazard
          221, // Use the gnome glider to travel to Karamja
          227, // Charter a ship from the shipyard in the far east of Karamja
          231, // Eat an oomlie wrap
          234, // Kill a deathwing in the dungeon under the Kharazi Jungle
          236, // Collect 5 palm leaves
          242, // Create an antivenom potion whilst standing in the horse shoe mine
          295, // Catch some anchovies in Al-Kharid
          297, // Mine some iron ore at the Al-Kharid mine
          299, // Complete a lap of the Al-Kharid rooftop course
          300, // Grapple across the River Lum
          301, // Purchase an upgraded device from Ava
          310, // Craft some lava runes at the Fire Altar in Al-Kharid
          311, // Cast Bones to Peaches in Al-Kharid Palace
          316, // Take the train from Dorgesh-Kaan to Keldagrim
          317, // Purchase some Barrows gloves from the Culinaromancer's Chest
          320, // Recharge your prayer at the Duel Arena with Smite activated
          322, // Steal from the Dorgesh-Kaan rich chest
          323, // Pickpocket Movario on the Dorgesh-Kaan Agility Course
          324, // Chop some magic logs at the magic training arena
          327, // Perform the Quest point cape emote in the Wise Old Man's house
          382, // Select a colour for your kitten
          383, // Use the Spirit tree in the north-eastern corner of Grand Exchange
          390, // Pick a white tree fruit
          391, // Use the balloon to travel from Varrock
          393, // Trade furs with the Fancy Dress Seller for a Spottier cape and equip it
          396, // Teleport to Paddewwa
          404, // Use Lunar magic to make 20 mahogany planks in the Varrock Lumber Yard
          406 // Smith and fletch ten rune darts within Varrock
        ),
        leagueStatus = LeagueStatus(
          leaguePoints = 0,
          completedTasks = Set.empty,
          skillsUnlocked = Skill.values.toSet
        )
      ),
      expMultipliers = List(ExpMultiplier(
        Skill.values.toSet,
        ExpMultiplier.Kind.Multiplicative,
        base = 5.0,
        thresholds = List(
          8.0 -> ExpMultiplier.Condition.LeaguePoints(500),
          12.0 -> ExpMultiplier.Condition.LeaguePoints(4000),
          16.0 -> ExpMultiplier.Condition.LeaguePoints(15000),
        )
      )),
      maybeLeaguePointScoring = Some(LeaguePointScoring(
        LeaguesII,
        Map(
          LeagueTaskTier.Easy -> 10,
          LeagueTaskTier.Medium -> 50,
          LeagueTaskTier.Hard -> 100,
          LeagueTaskTier.Elite -> 250,
          LeagueTaskTier.Master -> 500
        )
      ))
    )
}
