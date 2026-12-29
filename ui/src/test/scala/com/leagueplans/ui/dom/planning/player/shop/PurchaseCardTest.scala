package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopLine
import com.leagueplans.ui.dom.planning.player.shop.PurchaseCard.Entry
import com.leagueplans.ui.dom.planning.player.shop.ShopBuying.Bought
import com.leagueplans.ui.model.player.shop.TestShops.*
import com.raquo.airstream.core.Transaction
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PurchaseCardTest extends AnyFreeSpec with Matchers with EitherValues {
  "PurchaseCard" - {
    val line: ShopLine = purchases.terms(shop.id, knife.id).value

    "starts on the stock that the step's purchase says is there, when opened by a click" in {
      val bought = Bought(0, buy(knife, 14).copy(arrivalStock = Some(3)))
      var opened = Option.empty[Entry]
      // Clicks are dealt with in a transaction, which holds changes back until it ends
      Transaction(_ => opened = Some(Entry(line, initialAmount = 1, Some(bought))))
      opened.map(_.arrivalText.now()) shouldBe Some("3")
      opened.flatMap(_.arrivalStock.now()) shouldBe Some(3)
    }

    "starts on a full shop for a new purchase" in {
      Entry(line, initialAmount = 1, initial = None).arrivalText.now() shouldBe "5"
    }
  }
}
