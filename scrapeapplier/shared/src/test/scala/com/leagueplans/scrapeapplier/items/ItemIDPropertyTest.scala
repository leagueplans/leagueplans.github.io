package com.leagueplans.scrapeapplier.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, Item, ItemChangeset, ItemData}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal
import org.scalacheck.Gen
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks

import scala.jdk.CollectionConverters.IterableHasAsScala

/** Saved plans refer to items by ID alone, so no review may change what an ID means. Applies several
  * random scrapes in a row, with random answers, and checks what became of every ID after each. */
final class ItemIDPropertyTest extends AnyFreeSpec with Matchers with ScalaCheckDrivenPropertyChecks {
  override implicit val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 1000)

  /** One scrape and the answers given to it */
  private final case class Review(changeset: ItemChangeset, decisions: ReviewDecisions) {
    def resolve(accepted: AcceptedItems): OutputResolver.Resolution =
      OutputResolver.resolve(changeset, IDMap.from(accepted), accepted.data, accepted.retired, decisions)

    def problems(accepted: AcceptedItems): List[String] =
      ApplyPreview
        .from(changeset, IDMap.from(accepted), accepted.data, decisions, resolve(accepted))
        .problems
  }

  private final case class Applied(before: AcceptedItems, review: Review) {
    val resolution: OutputResolver.Resolution = review.resolve(before)
    val after: AcceptedItems = resolution.accepted
  }

  // Few enough that pages often disappear and come back
  private val keys =
    (1 to 8).toList.flatMap(page => List(InfoboxKey(page, List.empty), InfoboxKey(page, List("Charged"))))

  private val nothingAccepted = AcceptedItems(nextID = 0, Vector.empty, Map.empty)

  private val imagesGen: Gen[NonEmptyList[ItemData.Image]] =
    Gen.identifier.map(hash => NonEmptyList.of(ItemData.Image(Item.Image.Bin(1), "png", hash, "0123abcd")))

  private val itemGen: Gen[ItemData] =
    for {
      name <- Gen.oneOf("Bucket", "Spade", "Shears", "Anvil")
      images <- imagesGen
    } yield ItemData(
      gameID = None,
      name = name,
      examine = "",
      images = images,
      bankable = Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private def traverse[A, B](as: List[A])(f: A => Gen[B]): Gen[List[B]] =
    Gen.sequence(as.map(f)).map(_.asScala.toList)

  private def reviewGen(accepted: AcceptedItems): Gen[Review] = {
    val known = accepted.data.toMap
    val ids = accepted.ids

    for {
      found <- Gen.someOf(keys.filterNot(known.contains)).map(_.toList)
      added <- traverse(found)(key => itemGen.map(key -> _))
      fates <- traverse(known.keys.toList.sorted)(key =>
        Gen.frequency(4 -> "same", 3 -> "removed", 2 -> "modified", 1 -> "reimaged").map(key -> _)
      )
      withFate = (fate: String) => fates.collect { case (key, `fate`) => key }
      modified <- traverse(withFate("modified"))(key => itemGen.map(ItemChangeset.Modified(key, known(key), _)))
      reimaged <- traverse(withFate("reimaged"))(key => imagesGen.map(key -> _))
      removals <- removalsGen(withFate("removed"), found, ids)
      rejected <- Gen.someOf(modified.map(_.key))
    } yield Review(
      ItemChangeset(
        added = added,
        removed = withFate("removed").map(key => key -> known(key)),
        modified = modified,
        reimaged = reimaged,
        withheld = List.empty,
        unreadablePages = List.empty,
        failedRequests = List.empty
      ),
      ReviewDecisions(removals, rejected.toSet)
    )
  }

  /** An answer for each removed item, as the review tool would allow */
  private def removalsGen(
    removed: List[InfoboxKey],
    added: List[InfoboxKey],
    ids: Map[InfoboxKey, Item.ID]
  ): Gen[Map[InfoboxKey, Option[Removal]]] =
    for {
      kinds <- traverse(removed)(key => Gen.oneOf("retained", "moved", "merged", "gone").map(key -> _))
      withKind = (kind: String) => kinds.collect { case (key, `kind`) => key }
      destinations <- Gen.pick(math.min(withKind("moved").size, added.size), added)
      moves = withKind("moved").zip(destinations).toMap
      // Something has to survive for the others to be merged into
      targets = (ids -- withKind("merged") -- withKind("gone")).values.toList
      merges <-
        if (targets.isEmpty) Gen.const(List.empty)
        else traverse(withKind("merged"))(key => Gen.oneOf(targets).map(key -> _))
    } yield {
      val unchanged = removed.map(_ -> Some(Removal.Retained)).toMap
      unchanged ++
        moves.view.mapValues(to => Some(Removal.MovedTo(to))) ++
        merges.map((key, target) => key -> Some(Removal.MergedInto(target))) ++
        withKind("gone").map(_ -> Some(Removal.Gone))
    }

  private def historyGen(accepted: AcceptedItems, reviews: Int): Gen[List[Applied]] =
    if (reviews == 0) Gen.const(List.empty)
    else
      for {
        review <- reviewGen(accepted)
        applied = Applied(accepted, review)
        rest <- historyGen(applied.after, reviews - 1)
      } yield applied :: rest

  /** Checks each of several reviews, applied one after another */
  private def forEveryReview(check: Applied => Assertion): Assertion =
    forAll(historyGen(nothingAccepted, reviews = 6))(history => forEvery(history)(check))

  private def forEvery(history: List[Applied])(check: Applied => Assertion): Assertion = {
    history.foreach(check)
    succeed
  }

  "Applying reviews of random scrapes" - {
    "keeps every ID ever given out either live or retired, and never both" in
      forEveryReview { applied =>
        val live = applied.after.items.map((_, id, _) => id: Int).toList
        val retired = applied.after.retired.keys.map(id => id: Int).toList
        (live ++ retired).sorted shouldBe (0 until applied.after.nextID).toList
      }

    "keeps the ID of every item whose page stayed" in
      forEveryReview { applied =>
        val before = applied.before.ids
        val after = applied.after.ids
        before.keySet.intersect(after.keySet).foreach(key => after(key) shouldBe before(key))
        succeed
      }

    "only gives new items IDs that were never used before" in
      forEveryReview { applied =>
        val moved = applied.review.decisions.claimedAdditions
        applied.review.changeset.added.map(_._1).filterNot(moved.contains).foreach(key =>
          (applied.after.ids(key): Int) should be >= applied.before.nextID
        )
        succeed
      }

    "never brings a retired item back" in
      forEveryReview { applied =>
        applied.before.retired.keySet -- applied.after.retired.keySet shouldBe empty
      }

    "leads every merge to an item that a plan can show" in
      forEveryReview { applied =>
        val live = applied.after.ids.values.toSet
        val retired = applied.after.retired
        retired.values.collect { case Retirement.MergedInto(target) => target }.foreach(target =>
          (live.contains(target) || retired.get(target).exists(_.isInstanceOf[Retirement.Gone])) shouldBe true
        )
        succeed
      }

    "changes nothing when the same review is applied again" in
      forEveryReview(applied => applied.review.resolve(applied.after).accepted shouldBe applied.after)

    "passes the checks made before a review is applied" in
      forEveryReview(applied => applied.review.problems(applied.before) shouldBe empty)
  }
}
