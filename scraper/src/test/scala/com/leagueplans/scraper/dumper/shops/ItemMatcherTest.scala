package com.leagueplans.scraper.dumper.shops

import cats.data.NonEmptyList
import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, Item, ItemData}
import com.leagueplans.scraper.dumper.shops.ItemMatcher.Infobox
import com.leagueplans.scraper.wiki.model.ResolvedTitle
import io.circe.Json
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemMatcherTest extends AnyFreeSpec with Matchers {
  private val pageID = 10

  private def infobox(version: String, gameID: Int): Infobox =
    Json.obj(
      "page_name" -> Json.fromString("Lantern"),
      "page_name_sub" -> Json.fromString(s"Lantern#$version"),
      "version_anchor" -> Json.fromString(version),
      "value" -> Json.fromInt(20),
      "item_id" -> Json.arr(Json.fromString(gameID.toString))
    ).as[Infobox].fold(throw _, identity)

  private val unlit =
    (
      InfoboxKey(pageID, List("Unlit")),
      Item.ID(1),
      ItemData(
        gameID = Some(100),
        "Lantern",
        examine = "",
        NonEmptyList.one(ItemData.Image(Item.Image.Bin(1), "png", "", "")),
        Item.Bankable.Yes(stacks = true),
        stackable = false,
        noteable = true,
        equipmentType = None
      )
    )

  private val matcher =
    ItemMatcher(
      Map("Lantern" -> ResolvedTitle("Lantern", Some(pageID), None)),
      List(infobox("Unlit", 100), infobox("Lit", 200)),
      AcceptedItems(nextID = 2, Vector(unlit), retired = Map.empty)
    )

  "ItemMatcher" - {
    "doesn't take another version instead, even if it's the page's only one among our items" in {
      matcher.find("Lantern#Unlit").map(_.item) shouldBe Some(Item.ID(1))
      matcher.find("Lantern#Lit") shouldBe None
    }
  }
}
