package com.leagueplans.scrapeapplier.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal
import org.scalatest.Assertion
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
          AutomaticReview(changeset, ReviewDecisions(Map.empty, Set.empty), List.empty, List.empty, List.empty)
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
        keepsTheBucket(ItemChangeset.empty.copy(removed = List(bucket))).heldBackAdditions shouldBe empty
      }

      "when several added items have its game ID" in {
        val another = key(11) -> item("Metal pail for coal", Some(100))

        keepsTheBucket(
          ItemChangeset.empty.copy(added = List(renamedBucket, another), removed = List(bucket))
        ).heldBackAdditions.map(_.key) shouldBe List(renamedBucket._1, another._1)
      }

      "when several removed items have its game ID" in {
        val another = key(3) -> item("Metal pail for coal", Some(100))

        val review =
          keepsTheBucket(
            ItemChangeset.empty.copy(added = List(renamedBucket), removed = List(bucket, another)),
            baseline :+ another
          )

        review.kept shouldBe List(bucket, another)
        review.heldBackAdditions.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when an item that stayed has its game ID" in {
        keepsTheBucket(
          ItemChangeset.empty.copy(added = List(renamedBucket), removed = List(bucket)),
          baseline :+ (key(3) -> item("Metal pail for coal", Some(100)))
        ).heldBackAdditions.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when an item that stayed was given its game ID" in {
        keepsTheBucket(
          ItemChangeset.empty.copy(
            added = List(renamedBucket),
            removed = List(bucket),
            modified = List(ItemChangeset.Modified(spade._1, spade._2, item("Spade", Some(100))))
          )
        ).heldBackAdditions.map(_.key) shouldBe List(renamedBucket._1)
      }

      "when a request failed, as its page may not have been fetched" in {
        keepsTheBucket(
          ItemChangeset.empty.copy(
            added = List(renamedBucket),
            removed = List(bucket),
            failedRequests = List("GET https://example.com")
          )
        ).heldBackAdditions.map(_.key) shouldBe List(renamedBucket._1)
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

        review.heldBackAdditions shouldBe
          List(AutomaticReview.HeldBackAddition(live._1, live._2, List(bucket._1)))
        review.changeset shouldBe changeset.copy(added = List(chisel))
      }

      "when it could be an item whose own page couldn't be read" in {
        val changeset = ItemChangeset.empty.copy(added = List(renamedBucket), withheld = List(bucket))

        val review = AutomaticReview.from(changeset, baseline)

        review.heldBackAdditions shouldBe
          List(AutomaticReview.HeldBackAddition(renamedBucket._1, renamedBucket._2, List(bucket._1)))
        review.changeset.added shouldBe empty
        review.remaining shouldBe changeset
      }

      "when a request failed, as it may be a page that the scraper would have left out" in {
        val chisel = key(11) -> item("Chisel", Some(300))
        val changeset = ItemChangeset.empty.copy(added = List(chisel), failedRequests = List("GET https://example.com"))

        val review = AutomaticReview.from(changeset, baseline)

        review.heldBackAdditions shouldBe
          List(AutomaticReview.HeldBackAddition(chisel._1, chisel._2, resembles = List.empty))
        review.changeset.added shouldBe empty
        review.remaining shouldBe changeset
      }

      "but not when all it resembles is a removal that moved" in {
        val other = key(11) -> item("Bucket")
        val changeset =
          ItemChangeset.empty.copy(added = List(renamedBucket, other), removed = List(bucket))

        AutomaticReview.from(changeset, baseline).heldBackAdditions shouldBe empty
      }
    }

    "when a game ID passes from one item to another" - {
      val chisel = item("Chisel", Some(300))
      val bucketBecomesChisel = ItemChangeset.Modified(bucket._1, bucket._2, chisel)

      "holds back a change to a page that was reused, and the new page for its old item" in {
        val changeset = ItemChangeset.empty.copy(added = List(renamedBucket), modified = List(bucketBecomesChisel))

        val review = AutomaticReview.from(changeset, baseline)

        review.heldBackAdditions shouldBe
          List(AutomaticReview.HeldBackAddition(renamedBucket._1, renamedBucket._2, List(bucket._1)))
        review.heldBackModifications shouldBe List(bucketBecomesChisel)
        review.changeset shouldBe ItemChangeset.empty
        review.remaining shouldBe changeset
      }

      "holds back both changes when two pages swap items" in {
        val changeset =
          ItemChangeset.empty.copy(modified =
            List(
              ItemChangeset.Modified(bucket._1, bucket._2, spade._2),
              ItemChangeset.Modified(spade._1, spade._2, bucket._2)
            )
          )

        AutomaticReview.from(changeset, baseline).remaining shouldBe changeset
      }

      // If only the first change were held back, both pages would have the bucket's game ID by the
      // next scrape. Nothing would seem to have taken it, and the first change would be accepted.
      "holds back the change to the item that took it, though nothing took that item's own" in {
        val changeset =
          ItemChangeset.empty.copy(modified =
            List(bucketBecomesChisel, ItemChangeset.Modified(spade._1, spade._2, bucket._2))
          )

        AutomaticReview.from(changeset, baseline).remaining shouldBe changeset
      }

      "holds back a change that takes it from an item that was removed" in {
        val changeset =
          ItemChangeset.empty.copy(
            removed = List(bucket),
            modified = List(ItemChangeset.Modified(spade._1, spade._2, bucket._2))
          )

        AutomaticReview.from(changeset, baseline).remaining shouldBe changeset
      }

      "holds back a change that takes it from an item whose page couldn't be read" in {
        val changeset =
          ItemChangeset.empty.copy(
            modified = List(ItemChangeset.Modified(bucket._1, bucket._2, spade._2)),
            withheld = List(spade)
          )

        AutomaticReview.from(changeset, baseline).remaining shouldBe changeset
      }

      "holds back a change after a failed request, as the page that took it may not have been fetched" in {
        val changeset =
          ItemChangeset.empty.copy(
            modified = List(bucketBecomesChisel),
            failedRequests = List("GET https://example.com")
          )

        AutomaticReview.from(changeset, baseline).remaining shouldBe changeset
      }

      "holds back a change to an item, when a page with its old name couldn't be read" in {
        val changeset =
          ItemChangeset.empty.copy(
            modified = List(bucketBecomesChisel),
            unreadablePages = List(ItemChangeset.UnreadablePage(10, "Bucket"))
          )

        AutomaticReview.from(changeset, baseline).remaining shouldBe changeset
      }

      "takes no removal to be a page move, if an item that stayed had the same game ID before" in {
        val another = key(3) -> item("Metal pail for coal", Some(100))
        val changeset =
          ItemChangeset.empty.copy(
            added = List(renamedBucket),
            removed = List(another),
            modified = List(bucketBecomesChisel)
          )

        AutomaticReview.from(changeset, baseline :+ another).remaining shouldBe changeset
      }
    }

    "accepts a change of game ID" - {
      def accepts(changeset: ItemChangeset, baseline: Vector[(InfoboxKey, ItemData)] = baseline): Assertion = {
        val review = AutomaticReview.from(changeset, baseline)
        review.heldBackModifications shouldBe empty
        review.changeset.modified shouldBe changeset.modified
      }

      val corrected = ItemChangeset.Modified(bucket._1, bucket._2, item("Bucket", Some(101)))

      "when no other item has the old one" in {
        accepts(ItemChangeset.empty.copy(added = List(key(10) -> item("Chisel", Some(300))), modified = List(corrected)))
      }

      "when the only page that couldn't be read has another name" in {
        accepts(
          ItemChangeset.empty.copy(
            modified = List(corrected),
            unreadablePages = List(ItemChangeset.UnreadablePage(10, "Grapevine"))
          )
        )
      }

      "when the only other item with the old one already had it" in {
        val another = key(3) -> item("Metal pail for coal", Some(100))
        accepts(
          ItemChangeset.empty.copy(modified =
            List(corrected, ItemChangeset.Modified(another._1, another._2, item("Coal pail", Some(100))))
          ),
          baseline :+ another
        )
      }

      "when it's to or from having none" in {
        val rake = key(3) -> item("Rake")
        accepts(
          ItemChangeset.empty.copy(
            added = List(key(10) -> item("Chisel")),
            modified =
              List(
                ItemChangeset.Modified(bucket._1, bucket._2, item("Bucket")),
                ItemChangeset.Modified(rake._1, rake._2, item("Rake", Some(400)))
              ),
            unreadablePages = List(ItemChangeset.UnreadablePage(11, "Rake"))
          ),
          baseline :+ rake
        )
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
