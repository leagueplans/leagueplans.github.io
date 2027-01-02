package com.leagueplans.appdatabuilder

import cats.data.NonEmptyList
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, AcceptedShops, InfoboxKey, Item, ItemData, Place, RetiredItem, Shop, ShopLine}
import io.circe.parser.decode
import io.circe.syntax.EncoderOps
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{Assertion, EitherValues, LoneElement}

import java.nio.file.{Files, Path}
import java.util.Comparator
import scala.util.Using

final class AppDataBuilderTest extends AnyFreeSpec with Matchers with EitherValues with LoneElement {
  private def key(pageID: Int): InfoboxKey = InfoboxKey(pageID, List.empty)

  private def data(name: String, bins: Int*): ItemData =
    ItemData(
      gameID = None,
      name,
      examine = "",
      NonEmptyList.fromListUnsafe(bins.toList).map(bin => ItemData.Image(Item.Image.Bin(bin), "png", "hash", "sha1")),
      Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private val accepted =
    AcceptedItems(
      nextID = 14,
      Vector((key(1), Item.ID(11), data("Coins", 1, 5)), (key(2), Item.ID(10), data("Bucket", 1))),
      retired = Map(
        Item.ID(12) -> Retirement.MergedInto(Item.ID(10)),
        Item.ID(13) -> Retirement.Gone(key(3), data("Spade", 1))
      )
    )

  // Items 10 and 11, and 13, which has gone but is still shown in plans
  private val icons = Set("10/1.png", "11/1.png", "11/5.png", "13/1.png")

  private val places = Vector(Place("Abalone Cliffs", x = 3105, y = 2518, plane = 0, Place.Kind.Local))

  private def writePlaces(checkout: Path, places: String): Unit = {
    val directory = Files.createDirectories(checkout.resolve("places"))
    Files.writeString(directory.resolve("places.json"), places): Unit
  }

  private def withCheckout(items: String, icons: Set[String])(check: Path => Assertion): Assertion = {
    val checkout = Files.createTempDirectory("app-data-builder")
    try {
      val directory = Files.createDirectories(checkout.resolve("items"))
      Files.writeString(directory.resolve("items.json"), items)
      icons.foreach { icon =>
        val file = directory.resolve("icons").resolve(icon)
        Files.createDirectories(file.getParent)
        Files.writeString(file, "icon")
      }
      writePlaces(checkout, places.asJson.noSpaces)
      check(checkout)
    } finally
      Using.resource(Files.walk(checkout))(_.sorted(Comparator.reverseOrder[Path]).forEach(Files.delete(_)))
  }

  private def shop(selling: Int): Shop = {
    val price = ShopLine.Pricing.Fixed(NonEmptyList.one(ShopLine.Offer(1, List.empty)))
    val line = ShopLine(Item.ID(selling), price, stock = None, restockTicks = None, modes = Set.empty, label = None)
    Shop(Shop.ID(1), pageID = 5, "Shop", None, List.empty, List.empty, omittedTrades = 0, Vector(line))
  }

  private def writeShops(checkout: Path, shops: String, file: String = "shops.json"): Unit = {
    val directory = Files.createDirectories(checkout.resolve("shops"))
    Files.writeString(directory.resolve(file), shops): Unit
  }

  private def testProblems(accepted: AcceptedItems, icons: Set[String] = icons)(expected: String*): Assertion =
    withCheckout(accepted.asJson.noSpaces, icons)(checkout =>
      AppDataBuilder.build(checkout).left.value shouldBe expected.toList
    )

  "AppDataBuilder" - {
    "gives the app the accepted items, with their icons by ID" in
      withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
        val items = decode[Vector[Item]](AppDataBuilder.build(checkout).value.items).value
        items.map(item => (item.id: Int, item.name, item.images.toList.map(_._2.raw))) shouldBe
          Vector((10, "Bucket", List("10/1.png")), (11, "Coins", List("11/1.png", "11/5.png")))
      }

    "gives the app the items that have been retired" in
      withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
        val retired = decode[List[RetiredItem]](AppDataBuilder.build(checkout).value.retiredItems).value
        retired.collect { case merge: RetiredItem.MergedInto => merge } shouldBe
          List(RetiredItem.MergedInto(Item.ID(12), into = Item.ID(10)))
        retired.collect { case RetiredItem.Gone(item) => (item.id: Int, item.name) } shouldBe List((13, "Spade"))
      }

    "gives the app the accepted shops, for the items that are left" in
      withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
        // Item 12 was merged into item 10
        writeShops(checkout, AcceptedShops(nextID = 2, Vector(shop(selling = 12)), Map.empty).asJson.noSpaces)
        decode[AcceptedShops](AppDataBuilder.build(checkout).value.shops).value shouldBe
          AcceptedShops(nextID = 2, Vector(shop(selling = 10)), Map.empty)
      }

    "gives the app no shops if the data has none" in
      withCheckout(accepted.asJson.noSpaces, icons)(checkout =>
        decode[AcceptedShops](AppDataBuilder.build(checkout).value.shops).value shouldBe AcceptedShops.empty
      )

    "gives the app the wiki's places" in
      withCheckout(accepted.asJson.noSpaces, icons)(checkout =>
        decode[Vector[Place]](AppDataBuilder.build(checkout).value.wikiPlaces).value shouldBe places
      )

    "writes every file" in
      withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
        val output = checkout.resolve("output").resolve("game-data")
        AppDataBuilder.main(Array(checkout.toString, output.toString))

        AppDataBuilder.build(checkout).value shouldBe
          AppDataBuilder.AppData(
            Files.readString(output.resolve("items.json")),
            Files.readString(output.resolve("retiredItems.json")),
            Files.readString(output.resolve("shops.json")),
            Files.readString(output.resolve("wikiPlaces.json"))
          )
      }

    "refuses" - {
      "data it can't read" in
        withCheckout("""{"nextID":1}""", Set.empty)(checkout =>
          AppDataBuilder.build(checkout).left.value.loneElement should startWith("items.json could not be understood")
        )

      "data that would break saved plans" in
        testProblems(accepted.copy(nextID = 11))("Coins would hold item 11, at or above the next ID to hand out")

      "two items from one infobox, as applying a scrape would drop one" in
        testProblems(
          accepted.copy(items = accepted.items :+ (key(1), Item.ID(9), data("Coins", 1))),
          icons + "9/1.png"
        )("Items 9, 11 are all from the same infobox, on page 1")

      "an item without one of its icons" in
        testProblems(accepted, icons - "11/5.png")("Item 11 has no icon 5.png")

      "an item that has gone without its icon" in
        testProblems(accepted, icons - "13/1.png")("Item 13 has no icon 1.png")

      "shops it can't read" in
        withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
          writeShops(checkout, "{}")
          AppDataBuilder.build(checkout).left.value.loneElement should startWith("shops.json could not be understood")
        }

      "shops that would break saved plans" in
        withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
          writeShops(checkout, AcceptedShops(nextID = 1, Vector(shop(selling = 10)), Map.empty).asJson.noSpaces)
          AppDataBuilder.build(checkout).left.value shouldBe
            List("Shop 1 has an ID that's still to be given out, as the next is 1")
        }

      "shop overrides with mistakes, which would stop the next scrape" in
        withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
          writeShops(checkout, """{"regions":[],"shops":[]}""", "overrides.json")
          AppDataBuilder.build(checkout).isRight shouldBe true

          writeShops(checkout, """{"regions":[{"place":"Zanaris","region":"Elsewere","why":"?"}],"shops":[]}""", "overrides.json")
          AppDataBuilder.build(checkout).left.value shouldBe
            List("overrides.json: Zanaris has an unknown region: Elsewere")

          writeShops(checkout, "{}", "overrides.json")
          AppDataBuilder.build(checkout).left.value.loneElement should startWith("overrides.json could not be understood")
        }

      "places it can't read" in
        withCheckout(accepted.asJson.noSpaces, icons) { checkout =>
          writePlaces(checkout, """[{"name":"Abalone Cliffs"}]""")
          AppDataBuilder.build(checkout).left.value.loneElement should startWith("places.json could not be understood")
        }

      "writing anything when there's a problem" in
        withCheckout(accepted.asJson.noSpaces, Set.empty) { checkout =>
          val output = checkout.resolve("output")
          an[IllegalStateException] should be thrownBy AppDataBuilder.main(Array(checkout.toString, output.toString))
          Files.exists(output) shouldBe false
        }
    }
  }
}
