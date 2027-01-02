package com.leagueplans.scraper.wiki.decoder.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, Item}
import com.leagueplans.scraper.wiki.model.ItemInfobox
import com.leagueplans.scraper.wiki.model.PageDescriptor.Name
import com.leagueplans.scraper.wiki.model.WikiItem.{GameID, Infoboxes}
import com.leagueplans.scraper.wiki.parser.TermParser
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.EitherValues
import zio.{Runtime, Unsafe}

/** Reads pages as the scraper does, from their text to the items on them */
final class ItemPageTest extends AnyFreeSpec with Matchers with EitherValues {
  private val page = Name.Other("Page")

  /** Each infobox on a page, or why it couldn't be read, keyed by its version */
  private def read(text: String): List[Either[String, Infoboxes]] = {
    val terms = TermParser.parse(text).value
    Unsafe
      .unsafely(Runtime.default.unsafe.run(ItemPageObjectExtractor.extract(terms)).getOrThrowFiberFailure())
      .map(_.flatMap(ItemPageDecoder.decode(page, _)).left.map(_.getMessage))
  }

  private def readOne(text: String): Infoboxes =
    read(text) match {
      case List(only) => only.value
      case other => fail(s"Expected one item, but found $other")
    }

  private def byVersion(text: String): Map[List[String], Infoboxes] =
    read(text).map(_.value).map(item => item.version.raw -> item).toMap

  private def infobox(params: String*): String =
    params.mkString("{{Infobox Item\n|", "\n|", "\n}}")

  private val required = List("image = [[File:Logs.png]]", "examine = A number of wooden logs.", "stackable = No")

  "An item page" - {
    "with one version" - {
      "gives what its infobox says, and the usual for what it leaves out" in {
        val item = readOne(s"'''Logs''' are cut from trees.\n${infobox("id = 1511" +: required*)}\n==Creation==\n[[Trees]]")
        item.version.raw shouldBe List.empty
        item.item shouldBe plainInfobox(id = Some(GameID.Live(1511)))
        item.maybeBonuses shouldBe None
      }

      "reads how it's banked, noted, and stacked" in {
        readOne(infobox("image = [[File:Logs.png]]", "examine = x", "stackable = Yes", "bankable = No")).item.bankable shouldBe Item.Bankable.No
        val odd = readOne(infobox("stacksinbank = No" +: "noteable = No" +: required*)).item
        (odd.bankable, odd.noteable, odd.stackable) shouldBe (Item.Bankable.Yes(stacks = false), false, false)
      }

      "takes a blank value, or one that's only a comment, as left out" in {
        val item = readOne(infobox("bankable = <!-- if not no, remove this -->" +: "noteable =" +: "id = " +: required*))
        item.item shouldBe plainInfobox(id = None)
      }

      "reads its examine text without its links and notes" in {
        def examine(text: String) =
          readOne(infobox("image = [[File:Logs.png]]", s"examine = $text", "stackable = No")).item.examine
        examine("Made by [[Gnome|gnomes]], for [[gnome]]s{{sic}}.") shouldBe "Made by gnomes, for gnomes."
        examine("[[Gnome]]s, and [[wizard]] scholars.") shouldBe "Gnomes, and wizard scholars."
      }

      "reads its icons, with the amount each starts from" in {
        def icons(images: String) =
          readOne(infobox(s"image = $images", "examine = x", "stackable = Yes")).item.imageBins.toList.map((bin, file) => (bin.floor, file.raw))
        icons("[[File:Logs.png]]") shouldBe List((1, "Logs"))
        icons("[[File:Coins 1.png]] [[File:Coins 25.png]]\n[[File:Coins_100.png]]") shouldBe
          List((1, "Coins 1"), (25, "Coins 25"), (100, "Coins_100"))
      }

      "takes its ID in the live game, the lowest if there are several, before any other" in {
        def id(text: String) = readOne(infobox(s"id = $text" +: required*)).item.id
        id("beta7, hist3, 20, 9") shouldBe Some(GameID.Live(9))
        id("hist3, beta7") shouldBe Some(GameID.Beta(7))
        id("hist30, hist3") shouldBe Some(GameID.Historic(3))
        id("N/A") shouldBe None
      }

      "can't be read" - {
        "without an infobox" in {
          read("{{Infobox NPC|name = Bob}}").map(_.isLeft) shouldBe List(true)
        }

        "when something required is missing or can't be understood" in {
          required.indices.foreach(i => read(infobox(required.patch(i, Nil, 1)*)).map(_.isLeft) shouldBe List(true))
          read(infobox("id = soon" +: required*)).map(_.isLeft) shouldBe List(true)
          read(infobox("bankable = maybe" +: required*)).map(_.isLeft) shouldBe List(true)
        }
      }
    }

    "with several versions" - {
      "gives each its own values, and the shared ones where it has none" in {
        val items = byVersion(infobox(
          "version1 = Uncharged", "version2 = Charged", "id1 = 10", "id2 = 11", "stackable = No", "stackable2 = Yes",
          "examine1 = Dull.", "examine2 = Shiny.", "image = [[File:Ring.png]]"
        ))
        items.view.mapValues(_.item).mapValues(i => (i.id, i.examine, i.stackable)).toMap shouldBe Map(
          List("Uncharged") -> (Some(GameID.Live(10)), "Dull.", false),
          List("Charged") -> (Some(GameID.Live(11)), "Shiny.", true)
        )
      }

      "in a switch infobox, names each by its tab too, and leaves out what isn't an item" in {
        val versioned = infobox("version1 = Full" +: "version2 = Empty" +: required*)
        val text = s"{{Switch infobox|text1 = Gold|item1 = $versioned|text2 = Iron|item2 = ${infobox(required*)}|text3 = Seller|item3 = {{Infobox NPC|name = Bob}}}}"
        byVersion(text).keySet shouldBe Set(List("Gold", "Full"), List("Gold", "Empty"), List("Iron"))
      }
    }

    "that can be equipped" - {
      def bonuses(params: String*) = params.mkString("{{Infobox Bonuses|", "|", "}}")
      def slots(text: String) = byVersion(text).view.mapValues(_.maybeBonuses.map(_.equipmentType)).toMap
      val versions = infobox("version1 = Whole" +: "version2 = Broken" +: required*)

      "says where it's worn" in {
        slots(infobox(required*) + bonuses("slot = 2h")) shouldBe Map(List.empty -> Some(EquipmentType.TwoHanded))
        read(infobox(required*) + bonuses("slot = tail")).map(_.isLeft) shouldBe List(true)
      }

      "pairs each version with the bonuses of the same name" in {
        slots(versions + bonuses("version1 = Whole", "slot1 = head", "version2 = Broken", "slot2 = cape")) shouldBe
          Map(List("Whole") -> Some(EquipmentType.Head), List("Broken") -> Some(EquipmentType.Cape))
      }

      "uses bonuses under other names only when they all say the same" in {
        slots(versions + bonuses("version1 = A", "version2 = B", "slot = head")) shouldBe
          Map(List("Whole") -> Some(EquipmentType.Head), List("Broken") -> Some(EquipmentType.Head))
        slots(versions + bonuses("version1 = A", "version2 = B", "slot1 = head", "slot2 = cape")) shouldBe
          Map(List("Whole") -> None, List("Broken") -> None)
      }

      "isn't worn anywhere in a version that says it can't be" in {
        slots(infobox("version1 = Whole" +: "version2 = Broken" +: "equipable2 = No" +: required*) + bonuses("slot = head")) shouldBe
          Map(List("Whole") -> Some(EquipmentType.Head), List("Broken") -> None)
      }
    }
  }

  /** What `required` says, with the usual for what it leaves out */
  private def plainInfobox(id: Option[GameID]) =
    ItemInfobox(
      id,
      NonEmptyList.one((Item.Image.Bin(1), Name.File("Logs", "png"))),
      "A number of wooden logs.",
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true
    )
}
