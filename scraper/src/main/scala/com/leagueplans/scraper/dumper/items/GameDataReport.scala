package com.leagueplans.scraper.dumper.items

import com.leagueplans.gamecache.CacheArchive

object GameDataReport {
  /** An item whose game IDs differ on some of its fields */
  final case class Dispute(item: String, gameIDs: List[Int], fields: List[GameFields.Field])

  /** Says which of the game's caches was used, and where the wiki was used in spite of it */
  def format(source: CacheArchive.Entry, disputes: List[Dispute]): String = {
    val introduction =
      s"""## 🎮 Game data
         |Read from ${source.describe}.""".stripMargin

    if (disputes.isEmpty) introduction
    else
      s"""$introduction
         |
         |The wiki gives these items several game IDs, which differ in the game's data, so the wiki's values were used:
         |
         |${disputes.sortBy(dispute => (dispute.item, dispute.gameIDs.headOption)).map(formatDispute).mkString("\n")}""".stripMargin
  }

  private def formatDispute(dispute: Dispute): String =
    s"- ${dispute.item}: ${dispute.fields.map(_.description).mkString(", ")} (game IDs ${dispute.gameIDs.mkString(", ")})"
}
