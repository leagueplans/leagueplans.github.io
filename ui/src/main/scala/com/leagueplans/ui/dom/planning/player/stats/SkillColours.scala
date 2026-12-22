package com.leagueplans.ui.dom.planning.player.stats

import com.leagueplans.common.model.Skill
import com.leagueplans.common.model.Skill.*

/** Each skill's colour, dark enough that light text reads on it. The skill rows fill with it, and
  * the skill cards use it for their progress bars.
  *
  * Inspired by RuneLite's skill colours, which a new skill's colour can start from:
  * https://github.com/runelite/runelite/blob/8616e205c63ab8e162b1ca182822438855af85f6/runelite-client/src/main/java/net/runelite/client/ui/SkillColor.java#L31
  */
object SkillColours {
  def apply(skill: Skill): String =
    skill match {
      case Attack => "#ab3729"
      case Defence => "#3e5a9d"
      case Strength => "#216a3b"
      case Hitpoints => "#a43a40"
      case Ranged => "#4c6420"
      case Prayer => "#625c42"
      case Magic => "#4a4ec2"
      case Cooking => "#8340a0"
      case Woodcutting => "#3e652d"
      case Fletching => "#176862"
      case Fishing => "#365f8c"
      case Firemaking => "#8e4c10"
      case Crafting => "#77553c"
      case Smithing => "#5b5c60"
      case Mining => "#426262"
      case Herblore => "#276a2e"
      case Agility => "#4040b0"
      case Thieving => "#74428e"
      case Slayer => "#8c2828"
      case Farming => "#366824"
      case Runecraft => "#6c5a28"
      case Hunter => "#6c5a34"
      case Construction => "#685a40"
      case Sailing => "#246574"
    }
}
