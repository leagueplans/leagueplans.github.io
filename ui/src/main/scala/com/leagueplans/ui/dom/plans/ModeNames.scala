package com.leagueplans.ui.dom.plans

import com.leagueplans.ui.model.player.mode.{LeaguesI, Mode}

/** What the welcome page calls each game mode, worked out from the mode's full name, such as
  * "Leagues VI: Demonic Pacts" */
object ModeNames {
  /** A mode's title among the older events, numbered like the leagues after it */
  def olderTitleOf(mode: Mode): String =
    if (mode == LeaguesI) "Leagues I" else shortName(mode)

  /** What follows the title in a mode's full name, such as "Raging Echoes" */
  def subtitleOf(mode: Mode): Option[String] =
    if (mode == LeaguesI) Some(LeaguesI.name)
    else mode.name.split(": ", 2) match {
      case Array("Deadman", _) => None
      case Array(_, subtitle) => Some(subtitle)
      case _ => None
    }

  /** The mode's name as people say it: "Leagues VI", or "Armageddon" for that Deadman event */
  def shortName(mode: Mode): String =
    mode.name.split(": ", 2) match {
      case Array("Deadman", event) => event
      case Array(name, _) => name
      case _ => mode.name
    }

  /** The name the form starts with for a mode, which the user can replace */
  def suggestedName(mode: Mode): String =
    s"My ${shortName(mode)} route"
}
