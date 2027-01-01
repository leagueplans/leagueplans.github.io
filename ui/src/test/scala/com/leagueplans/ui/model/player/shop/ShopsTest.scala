package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{AcceptedShops, Shop}
import io.circe.scalajs.convertJsonToJs
import io.circe.syntax.EncoderOps
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

final class ShopsTest extends AnyFreeSpec with Matchers {
  "Shops" - {
    "from the app's file" - {
      val other = TestShops.shop.copy(id = Shop.ID(4), name = "Gone fishing")
      val accepted = AcceptedShops(
        nextID = Shop.ID(5),
        Vector(TestShops.shop, other),
        retired = Map(TestShops.replaced -> Some(TestShops.shop.id), TestShops.gone -> None)
      )
      val shops = Shops.fromJson(convertJsonToJs(accepted.asJson)).toTry.get

      "finds each shop" in {
        shops.get(TestShops.shop.id) shouldBe Some(TestShops.shop)
        shops.get(other.id) shouldBe Some(other)
        shops.all.toSet shouldBe Set(TestShops.shop, other)
      }

      "finds the shop that replaced another" in {
        shops.get(TestShops.replaced) shouldBe Some(TestShops.shop)
      }

      "finds nothing for a shop that's gone, or was never there" in {
        shops.get(TestShops.gone) shouldBe None
        shops.get(Shop.ID(99)) shouldBe None
      }
    }

    "are none in a file without any" in {
      Shops.fromJson(convertJsonToJs(AcceptedShops.empty.asJson)).toTry.get.all shouldBe empty
    }

    "can't be read from something else" in {
      Shops.fromJson(js.Dynamic.literal(shops = js.Array(), retired = "none")).isLeft shouldBe true
    }
  }
}
