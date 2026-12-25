package com.leagueplans.scrapeapplier.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AutomaticReviewTest extends AnyFreeSpec with Matchers {
  private def key(pageID: Int): InfoboxKey = InfoboxKey(pageID, List.empty)

  private def item(name: String, gameID: Option[Int] = None): ItemData =
    ItemData(
      gameID = gameID,
      name = name,
      examine = s"It's a $name.",
      images = NonEmptyList.of(ItemData.Image(Item.Image.Bin(1), "png", "aaa", "0123abcd")),
      bankable = Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private val bucket = key(1) -> item("Bucket", Some(100))
  private val spade = key(2) -> item("Spade", Some(200))
  private val baseline = Vector(bucket, spade)

  // Nothing like the bucket but for its game ID, so that only the ID can match them
  private val renamedBucket = key(10) -> item("Wooden pail for water", Some(100))

  "AutomaticReview" - {
    "additions and modifications" - {
      "are accepted when they resemble no removal" in {
        val changeset =
          ItemChangeset.empty.copy(
            added = List(key(10) -> item("Chisel", Some(300))),
            modified = List(ItemChangeset.Modified(spade._1, spade._2, item("Shovel", Some(200))))
          )

        AutomaticReview.from(changeset, baseline) shouldBe
          AutomaticReview(changeset, ReviewDecisions(Map.empty, Set.empty), List.empty, List.empty)
      }
    }

    "a removal is a page move" - {
      "when one added item has its game ID" in {
        val changeset = ItemChangeset.empty.copy(added = List(renamedBucket), removed = List(bucket))

        AutomaticReview.from(changeset, baseline) shouldBe
          AutomaticReview(
            changeset,
            ReviewDecisions(Map(bucket._1 -> Some(Removal.MovedTo(renamedBucket._1))), Set.empty),
            List.empty,
            List.empty
          )
      }

      "when other items moved in the same scrape" in {
        val renamedSpade = key(11) -> item("Digging tool", Some(200))
        val changeset =
          ItemChangeset.empty.copy(added = List(renamedBucket, renamedSpade), removed = List(bucket, spade))

        AutomaticReview.from(changeset, baseline).decisions.removals shouldBe
          Map(
            bucket._1 -> Some(Removal.MovedTo(renamedBucket._1)),
            spade._1 -> Some(Removal.MovedTo(renamedSpade._1))
          )
      }
    }

    "a removal is kept" - {
      def keepsTheBucket(
        changeset: ItemChangeset,
        baseline: Vector[(InfoboxKey, ItemData)] = baseline
      ): AutomaticReview = {
        val review = AutomaticReview.from(changeset, baseline)
        review.decisions.removals(bucket._1) shouldBe Some(Removal.Retained)
        review.kept should contain(bucket)
        review
      }

      "when nothing was added" in {
        keepsTheBucket(ItemChangeset.empty.copy(removed = List(bucket))).heldBack shouldBe empty
      }

      "when several added items have its game ID" in {
        val another = key(11) -> item("Metal pail for coal", Some(100))

        keepsTheBucket(
          ItemChangeset.empty.copy(added = List(renamedBucket, another), removed = List(bucket))
        ).heldBack.map(_.key) shouldBe List(renamedBucket._1, another._1)
      }

      "when several removed items have its game ID" in {
        val another = key(3) -> item("Metal pail for coal", Some(100))

        val review =
          keepsTheBucket(
            ItemChangeset.empty.copy(added = List(renamedBucket), removed = List(bucket, another)),
            baseline :+ another
          )

        review.kept shouldBe List(bucket, another)
        review.heldBack.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when an item that stayed has its game ID" in {
        keepsTheBucket(
          ItemChangeset.empty.copy(added = List(renamedBucket), removed = List(bucket)),
          baseline :+ (key(3) -> item("Metal pail for coal", Some(100)))
        ).heldBack.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when an item that stayed was given its game ID" in {
        keepsTheBucket(
          ItemChangeset.empty.copy(
            added = List(renamedBucket),
            removed = List(bucket),
            modified = List(ItemChangeset.Modified(spade._1, spade._2, item("Spade", Some(100))))
          )
        ).heldBack.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when a request failed, as its page may not have been fetched" in {
        keepsTheBucket(
          ItemChangeset.empty.copy(
            added = List(renamedBucket),
            removed = List(bucket),
            failedRequests = List("GET https://example.com")
          )
        ).heldBack.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when neither it nor the added item has a game ID, however alike they are" in {
        val beta = key(1) -> item("Bucket")
        val live = key(10) -> item("Bucket")

        AutomaticReview
          .from(ItemChangeset.empty.copy(added = List(live), removed = List(beta)), Vector(beta))
          .decisions
          .removals shouldBe Map(beta._1 -> Some(Removal.Retained))
      }
    }

    "an addition is held back" - {
      "when it resembles a removal that was kept, naming the removal" in {
        val live = key(10) -> item("Bucket")
        val chisel = key(11) -> item("Chisel", Some(300))
        val changeset = ItemChangeset.empty.copy(added = List(live, chisel), removed = List(bucket))

        val review = AutomaticReview.from(changeset, baseline)

        review.heldBack shouldBe List(AutomaticReview.HeldBack(live._1, live._2, List(bucket._1)))
        review.changeset shouldBe changeset.copy(added = List(chisel))
      }

      "when it could be an item whose own page couldn't be read" in {
        val changeset = ItemChangeset.empty.copy(added = List(renamedBucket), withheld = List(bucket))

        val review = AutomaticReview.from(changeset, baseline)

        review.heldBack shouldBe
          List(AutomaticReview.HeldBack(renamedBucket._1, renamedBucket._2, List(bucket._1)))
        review.changeset.added shouldBe empty
        review.remaining shouldBe changeset
      }

      "when a request failed, as it may be a page that the scraper would have left out" in {
        val chisel = key(11) -> item("Chisel", Some(300))
        val changeset = ItemChangeset.empty.copy(added = List(chisel), failedRequests = List("GET https://example.com"))

        val review = AutomaticReview.from(changeset, baseline)

        review.heldBack shouldBe List(AutomaticReview.HeldBack(chisel._1, chisel._2, resembles = List.empty))
        review.changeset.added shouldBe empty
        review.remaining shouldBe changeset
      }

      "but not when all it resembles is a removal that moved" in {
        val other = key(11) -> item("Bucket")
        val changeset =
          ItemChangeset.empty.copy(added = List(renamedBucket, other), removed = List(bucket))

        AutomaticReview.from(changeset, baseline).heldBack shouldBe empty
      }
    }

    "leaves for a person only what it kept or held back" in {
      val live = key(11) -> item("Spade")
      val changeset =
        ItemChangeset.empty.copy(
          added = List(renamedBucket, live, key(12) -> item("Chisel", Some(300))),
          removed = List(bucket, spade),
          modified = List(ItemChangeset.Modified(key(3), item("Rake"), item("Garden rake")))
        )

      AutomaticReview.from(changeset, baseline).remaining shouldBe
        ItemChangeset.empty.copy(added = List(live), removed = List(spade))
    }

    "applying it" - {
      "keeps the ID of every accepted item, and gives none to what was held back" in {
        val live = key(11) -> item("Spade")
        val changeset =
          ItemChangeset.empty.copy(added = List(renamedBucket, live), removed = List(bucket, spade))
        val idMap = IDMap(Map(bucket._1 -> Item.ID(10), spade._1 -> Item.ID(11)), nextID = 12)

        val review = AutomaticReview.from(changeset, baseline)
        val resolution =
          OutputResolver.resolve(review.changeset, idMap, baseline, Map.empty, review.decisions)

        resolution.idMap shouldBe
          IDMap(Map(renamedBucket._1 -> Item.ID(10), spade._1 -> Item.ID(11)), nextID = 12)
        resolution.imagesToDelete shouldBe empty
        ApplyPreview
          .from(review.changeset, idMap, baseline, review.decisions, resolution)
          .problems shouldBe empty
      }
    }
  }
}
