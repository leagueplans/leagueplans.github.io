package com.leagueplans.scrapereviewer.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal
import com.leagueplans.scrapeapplier.items.{IDMap, ReviewDecisions}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ReviewProgressTest extends AnyFreeSpec with Matchers {
  private def key(pageID: Int): InfoboxKey = InfoboxKey(pageID, List.empty)

  private def item(name: String): ItemData =
    ItemData(
      gameID = None,
      name = name,
      examine = s"It's a $name.",
      images = NonEmptyList.of(ItemData.Image(Item.Image.Bin(1), "png", "aaa", "0123abcd")),
      bankable = Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private val idMap =
    IDMap((1 to 5).map(n => key(n) -> Item.ID(9 + n)).toMap, nextID = 15)

  private val changeset =
    ItemChangeset.empty.copy(
      added = List(key(20) -> item("Wooden pail")),
      removed = List(key(1) -> item("Bucket"), key(2) -> item("Spade"), key(3) -> item("Shears"), key(4) -> item("Rake"))
    )

  private def restored(removals: (InfoboxKey, Option[Removal])*): Map[InfoboxKey, Option[Removal]] =
    ReviewProgress
      .restore(ReviewProgress.print(ReviewDecisions(removals.toMap, Set.empty)), changeset, idMap)
      .removals

  "ReviewProgress" - {
    "restoring saved answers" - {
      "brings back every answer that still applies" in {
        val decisions =
          ReviewDecisions(
            Map(
              key(1) -> Some(Removal.MovedTo(key(20))),
              key(2) -> Some(Removal.MergedInto(Item.ID(14))),
              key(3) -> Some(Removal.Gone),
              key(4) -> Some(Removal.Retained)
            ),
            rejectedModifications = Set(key(5))
          )

        ReviewProgress.restore(ReviewProgress.print(decisions), changeset, idMap) shouldBe decisions
      }

      "leaves removals without an answer to be answered" in {
        restored(key(1) -> None, key(2) -> Some(Removal.Gone)) shouldBe
          Map(key(1) -> None, key(2) -> Some(Removal.Gone), key(3) -> None, key(4) -> None)
      }

      "drops an answer for an item that this changeset doesn't remove" in {
        restored(key(5) -> Some(Removal.Gone)).keySet shouldBe Set(key(1), key(2), key(3), key(4))
      }

      "asks again about a move to a page that this changeset doesn't add" in {
        restored(key(1) -> Some(Removal.MovedTo(key(21))))(key(1)) shouldBe None
      }

      "asks again about a merge into an item that's no longer accepted" in {
        restored(key(1) -> Some(Removal.MergedInto(Item.ID(9))))(key(1)) shouldBe None
      }

      "starts again when what was saved can't be read" in {
        ReviewProgress.restore("{", changeset, idMap) shouldBe ReviewDecisions.from(changeset)
      }
    }
  }
}
