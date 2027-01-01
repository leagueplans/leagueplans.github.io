package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.{AcceptedShops, Shop, ShopLine, ShopMode}
import com.leagueplans.scrapeapplier.shops.ShopSamples.*
import com.leagueplans.scrapeapplier.shops.ShopUpdate.{DetailsChange, Gone, LineChange}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopUpdateTest extends AnyFreeSpec with Matchers {
  private val before =
    AcceptedShops(
      nextID = 10,
      Vector(shop(3, 30, None, line(1)), shop(4, 40, None, line(1), line(2)), shop(5, 40, Some("Karamja gloves"), line(1))),
      retired = Map(Shop.ID(2) -> None)
    )

  private val unchanged =
    Vector(
      scraped(40, Some("Karamja gloves"), line(1)),
      scraped(40, None, line(1), line(2)),
      scraped(30, None, line(1))
    )

  "ShopUpdate" - {
    "changes nothing if the scrape found the same" in {
      ShopUpdate.from(before, unchanged) shouldBe
        ShopUpdate(before, Vector.empty, Vector.empty, Vector.empty, Vector.empty, Vector.empty)
    }

    "gives new shops the next IDs" in {
      val update = ShopUpdate.from(before, unchanged ++ Vector(scraped(60, None, line(1)), scraped(50, None, line(1))))
      update.added shouldBe Vector(shop(10, 50, None, line(1)), shop(11, 60, None, line(1)))
      update.accepted shouldBe AcceptedShops(12, before.shops ++ update.added, before.retired)
    }

    "never gives out the ID of a shop that was retired" in {
      ShopUpdate.from(AcceptedShops(3, Vector.empty, Map(Shop.ID(2) -> None)), unchanged).added.map(_.id) shouldBe
        Vector(Shop.ID(3), Shop.ID(4), Shop.ID(5))
    }

    "knows a shop whose label has only been reworded" in {
      val update = ShopUpdate.from(before, unchanged.updated(0, scraped(40, Some("karamja-gloves"), line(1))))
      update.added shouldBe empty
      update.gone shouldBe empty
      update.accepted.shops.last shouldBe shop(5, 40, Some("karamja-gloves"), line(1))
      update.details shouldBe
        Vector(DetailsChange(before.shops.last, shop(5, 40, Some("karamja-gloves"), line(1))))
    }

    "keeps a shop that has gone, and says what it may have become" in {
      val update = ShopUpdate.from(before, unchanged.updated(0, scraped(40, Some("With gloves"), line(1))) :+ scraped(70, None))
      update.gone shouldBe Vector(Gone(before.shops.last, Vector(shop(10, 40, Some("With gloves"), line(1)))))
      update.accepted.shops should contain allElementsOf before.shops
    }

    "accepts changes to what a shop sells" in {
      val after = shop(4, 40, None, line(1, fixed(1 -> 6)), line(3))
      val update = ShopUpdate.from(before, unchanged.updated(1, scraped(40, None, after.lines*)))

      update.accepted.shops should contain(after)
      update.changes should contain theSameElementsAs List(
        LineChange(after, Some(line(1)), Some(line(1, fixed(1 -> 6)))),
        LineChange(after, Some(line(2)), None),
        LineChange(after, None, Some(line(3)))
      )
      update.held shouldBe empty
    }

    "tells apart the terms that an item is sold on in different modes" in {
      val inLeague = line(1, fixed(1 -> 9), Set(ShopMode.DemonicPactsLeague))
      val update = ShopUpdate.from(before, unchanged.updated(2, scraped(30, None, line(1), inLeague)))
      update.changes.map(change => (change.before, change.after)) shouldBe Vector((None, Some(inLeague)))
    }

    "bundles" - {
      val bundled = before.copy(shops = Vector(shop(3, 30, None, line(1, fixed(250 -> 35)))))

      def update(updated: ShopLine): ShopUpdate =
        ShopUpdate.from(bundled, Vector(scraped(30, None, updated)))

      "keep their old price if their size changes, but nothing else does" in {
        val changed = line(1, fixed(1 -> 35)).copy(stock = Some(9))
        val result = update(changed)
        result.accepted.shops.flatMap(_.lines) shouldBe Vector(line(1, fixed(250 -> 35)).copy(stock = Some(9)))
        result.held.map(_.after) shouldBe Vector(Some(changed))
        result.changes shouldBe empty
      }

      "take a new price if their size is the same" in {
        update(line(1, fixed(250 -> 40))).accepted.shops.flatMap(_.lines) shouldBe Vector(line(1, fixed(250 -> 40)))
      }

      "can have another size added" in {
        val result = update(line(1, fixed(250 -> 35, 1 -> 1)))
        result.held shouldBe empty
        result.changes should have size 1
      }
    }

    "says when a price has switched between rising and never changing" in {
      def isDifferent(before: Option[ShopLine], after: Option[ShopLine]): Boolean =
        LineChange(before = before, after = after, shop = shop(1, 1, None)).isDifferentKindOfPrice

      isDifferent(Some(line(1, rising)), Some(line(1))) shouldBe true
      isDifferent(Some(line(1)), Some(line(1, rising))) shouldBe true
      isDifferent(Some(line(1)), Some(line(1, fixed(1 -> 6)))) shouldBe false
      isDifferent(None, Some(line(1))) shouldBe false
    }
  }

}
