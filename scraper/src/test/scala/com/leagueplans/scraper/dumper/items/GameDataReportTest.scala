package com.leagueplans.scraper.dumper.items

import com.leagueplans.gamecache.CacheArchive
import com.leagueplans.scraper.dumper.items.GameDataReport.Dispute
import com.leagueplans.scraper.dumper.items.GameFields.Field
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant

final class GameDataReportTest extends AnyFreeSpec with Matchers {
  private val source = CacheArchive.Entry(2807, Some(243), Instant.parse("2026-12-16T13:45:05Z"))

  "GameDataReport" - {
    "names the cache" in {
      GameDataReport.format(source, List.empty) shouldBe
        """## 🎮 Game data
          |Read from cache 2807 (build 243, archived 2026-12-16T13:45:05Z).""".stripMargin
    }

    "lists the items whose game IDs differ, by name" in {
      val report = GameDataReport.format(
        source,
        List(
          Dispute("Pot (Large)", List(3, 4), List(Field.StacksInBank)),
          Dispute("Bucket", List(1, 2), List(Field.Examine, Field.Slot))
        )
      )
      report.linesIterator.toList.takeRight(2) shouldBe List(
        "- Bucket: examine text, equipment slot (game IDs 1, 2)",
        "- Pot (Large): stacking in the bank (game IDs 3, 4)"
      )
    }
  }
}
