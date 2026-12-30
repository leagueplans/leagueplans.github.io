package com.leagueplans.scraper.dumper.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ChangesetComputerTest extends AnyFreeSpec with Matchers {
  "ChangesetComputer" - {
    "withholds the accepted items on a page that couldn't be read, and names one that holds none" in {
      val bucket =
        ItemData(
          gameID = Some(100),
          name = "Bucket",
          examine = "It's a wooden bucket.",
          images = NonEmptyList.of(ItemData.Image(Item.Image.Bin(1), "png", "aaa", "0123abcd")),
          bankable = Item.Bankable.No,
          stackable = false,
          noteable = false,
          equipmentType = None
        )
      val key = InfoboxKey(1, List.empty)

      ChangesetComputer.compute(
        previousItems = Map(key -> bucket),
        newItems = Map.empty,
        failedPages = Map(1 -> "Bucket", 2 -> "Grapevine"),
        failedRequests = List.empty
      ) shouldBe
        ItemChangeset.empty.copy(
          withheld = List(key -> bucket),
          unreadablePages = List(ItemChangeset.UnreadablePage(2, "Grapevine"))
        )
    }
  }
}
