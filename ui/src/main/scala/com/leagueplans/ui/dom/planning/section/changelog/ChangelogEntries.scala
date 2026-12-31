package com.leagueplans.ui.dom.planning.section.changelog

import com.leagueplans.ui.dom.planning.section.SectionKey
import com.leagueplans.ui.dom.planning.section.changelog.ChangelogEntry.Date

/** Newest first */
object ChangelogEntries {
  val all: List[ChangelogEntry] = List(
    ChangelogEntry(Date(2027, 1, 2), "Shops")(
      Para(
        "The new Shops section can be used to plan what you'll buy, and what it'll cost. Focus a step, then search" +
          " for an item and pick a shop that sells it. Enter an amount and click Buy to add the purchase to your step."
      ),
      Para(
        "In recent leagues, shops restock after every click, so the planner works out how many clicks you'll need." +
          " Buying fewer per click can cost less, and you can pick the balance of cost and clicks that suits you." +
          " In other game modes, the planner counts the worlds you'll hop between, or the times you'll reopen the" +
          " shop, instead."
      ),
      Bullets(
        "Enter an amount beside an item's name to compare what every shop charges for it. Where shops differ, you" +
          " can sort them by the cheapest, or by the fewest clicks.",
        "You can also browse shops by kind or location. The In this plan tab lists the shops you're already using.",
        "Switch a list of shops from List to Map to see where they are. Tick \"Show my steps\" to see which are near" +
          " your route.",
        "The step details panel shows what each purchase costs. Click the number you buy per click to change it.",
        "Click an item in the Items section, then the button that says how many shops sell it, to see where to buy" +
          " more."
      ),
      OpenSection(SectionKey.Shops)
    ),
    ChangelogEntry(Date(2026, 12, 28), "Map")(
      Para(
        "The new Map section can be used to plot out your route. Focus a step, then ", Keys("Ctrl"),
        " + click on the map to place it. On a Mac, use ", Keys("Cmd"), " instead of ", Keys("Ctrl"), "."
      ),
      Para(
        "The map follows the focused step. Lines show where your route has just come from and where it goes" +
          " next, and the places you'll reach soon stand out from the rest of your plan."
      ),
      Bullets(
        "Hover over a marker to see the steps that happen there. Click a step in the list to focus it.",
        "You can switch the map to look at dungeons, caves, and other areas using the dropdown in the top left." +
          " Click a folded map icon to follow an entrance to the map it leads to.",
        "The numbered buttons on the left switch between floors. A stairs icon beside a marker means your route" +
          " goes up or down there.",
        "Search for a place by name with the box at the top.",
        "The eye button hides your steps for a clear look at the map. The settings button beside it can be used" +
          " to change how much of your route is drawn.",
        "The step details panel shows where a step happens on a small map."
      ),
      OpenSection(SectionKey.Map)
    ),
    ChangelogEntry(Date(2026, 10, 16), "Repeat a step until a goal is met")(
      Para(
        "A step can now repeat until a skill reaches a level or an amount of xp, until you've gathered or used" +
          " up enough of an item, until your inventory is full, or until the step or the plan reaches a time." +
          " Switch the step's Repeat row from ×N to Until, then add a condition."
      ),
      Para(
        "The planner works out how many times the step needs to run and shows the count beside it. If the step" +
          " would never reach its goal, it tells you why."
      )
    ),
    ChangelogEntry(Date(2026, 10, 10), "Revamped plan management")(
      Para(
        "The site now opens straight into the plan you last had open. To switch to another plan, click your" +
          " plan's name at the top of the page. New plans and plan files are added from there too."
      ),
      Para(
        "Renaming, changing the game mode, copying, downloading and deleting a plan have moved to the new" +
          " Settings section. Plan files can now be imported whether they end in .plan or .plan.gz."
      ),
      Para("The changelog lives here now. A dot on its icon means there's something you haven't read."),
      OpenSection(SectionKey.Settings)
    ),
    ChangelogEntry(Date(2026, 10, 7), "Revamped planning page")(
      Bullets(
        "A column of icons down the left now switches between your items, stats, quests, diaries and so on," +
          " in place of the tabs that sat above your character.",
        "The step editor sits beside your steps, where you can resize or hide it. Click an effect's amount" +
          " to change it, or drag effects and requirements to reorder them or move them to another step.",
        "Your bank, inventory and worn equipment look and work like they do in game. Click an item to bank," +
          " withdraw, wear or drop it, or drag it where you want it. Searching the bank finds items you" +
          " don't have yet, so you can add them.",
        "The bank has the game's Withdraw as Item/Note and quantity buttons, and amounts accept 10k, 1.5m and so on.",
        "Banks have 900 slots, plus 20 each for a Jagex Account and an authenticator. Click the bank's slot" +
          " count to set a bank PIN or buy more space."
      ),
      OpenSection(SectionKey.Items)
    ),
    ChangelogEntry(Date(2026, 10, 3), "Undo and redo")(
      Para(
        Keys("Ctrl", "Z"), " undoes your last change to your steps, and ", Keys("Ctrl", "Shift", "Z"),
        " redoes it. On a Mac, use ", Keys("Cmd"), " instead of ", Keys("Ctrl"), "."
      )
    ),
    ChangelogEntry(Date(2026, 10, 2), "Sailing")(
      Para("Sailing is in the Skills section, and your steps can gain Sailing experience or require a Sailing level."),
      OpenSection(SectionKey.Skills)
    ),
    ChangelogEntry(Date(2026, 10, 1), "New keyboard shortcuts")(
      Bullets(
        Seq(Keys("Alt"), " + arrow keys moves the focused step."),
        Seq(Keys("E"), " edits the focused step's description."),
        Seq(Keys("Ctrl", "C"), ", ", Keys("Ctrl", "X"), " and ", Keys("Ctrl", "V"), " copy, cut and paste the focused step."),
        Seq("On a Mac, use ", Keys("Cmd"), " instead of ", Keys("Ctrl"), ".")
      ),
      Para("The keyboard icon above your steps lists every shortcut.")
    ),
    ChangelogEntry(Date(2026, 4, 15), "Leagues VI today!")(
      Para(
        "Every Leagues VI task is now in the planner, and the exp multiplier thresholds match the launch day" +
          " blog post."
      )
    )
  )
}
