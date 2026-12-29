package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.Shop
import com.leagueplans.ui.model.player.shop.ShopPage
import com.leagueplans.ui.model.player.shop.TestShops.shop
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StockChoiceTest extends AnyFreeSpec with Matchers {
  private def tiers(labels: String*) =
    StockChoice.tiers(ShopPage(1, labels.toList.zipWithIndex.map((label, id) => shop.copy(id = Shop.ID(id), label = Some(label)))))
      .map(_.map(tier => (tier.goods, tier.progress, tier.table: Int)))

  "StockChoice" - {
    "splits stock that depends on Recipe for Disaster into goods and progress, food first" in {
      tiers("0 Subquests", "1 Subquest", "full, diary", "food, 3 Subquests", "food, full") shouldBe Some(List(
        ("Food", "3 sub-quests done", 3),
        ("Food", "Recipe for Disaster complete", 4),
        ("Equipment", "No sub-quests done", 0),
        ("Equipment", "1 sub-quest done", 1),
        ("Equipment", "Complete, with the elite diary", 2)
      ))
    }

    "leaves other stock as it is" in {
      tiers("Ring of Charos", "1 Subquest") shouldBe None
    }
  }
}
