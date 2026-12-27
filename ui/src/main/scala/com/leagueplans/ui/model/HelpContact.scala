package com.leagueplans.ui.model

/** Who players can ask for help, or give feedback to. It's here so that everywhere that mentions it agrees. */
object HelpContact {
  val discordHandle: String = "@granarder"

  /** For use in a sentence, where there's no Discord icon beside it */
  val description: String = s"$discordHandle on Discord"
}
