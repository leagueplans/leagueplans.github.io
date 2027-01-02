package com.leagueplans.gamecache

import com.leagueplans.common.model.EquipmentType
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class GameItemsTest extends AnyFreeSpec with Matchers {
  private def read(definitions: Definition*): Map[Int, GameItem] = {
    val files = Definition.toFiles(Definition.realistic ++ definitions)
    GameItems.read(files.index, files.items)
  }

  private def readOne(definition: Definition): GameItem =
    read(definition)(definition.id)

  "GameItems" - {
    "stacking" - {
      def test(stackable: Int, inInventory: Option[Boolean], inBank: Boolean): Assertion = {
        val item = readOne(Definition(1, stackable = stackable))
        item.stackable shouldBe inInventory
        item.stacksInBank shouldBe inBank
      }

      "0 stacks only in the bank" in test(0, inInventory = Some(false), inBank = true)
      "1 stacks everywhere" in test(1, inInventory = Some(true), inBank = true)
      "2 doesn't stack in the bank, and doesn't say about the inventory" in test(2, inInventory = None, inBank = false)
    }

    "notes" - {
      "an item with a noted form can be noted" in {
        read(Definition.noted(id = 1, noteID = 2)*)(1).noteable shouldBe true
      }

      "an item without one can't, whether it stacks or not" in {
        List(0, 1, 2).foreach(stackable => readOne(Definition(1, stackable = stackable)).noteable shouldBe false)
      }

      "a note can't be noted itself, and stacks" in {
        val note = read(Definition.noted(id = 1, noteID = 2)*)(2)
        note.noteable shouldBe false
        note.stackable shouldBe Some(true)
        note.stacksInBank shouldBe true
      }
    }

    "examine text" - {
      "is the game's" in {
        readOne(Definition(1, examine = Some("It's a pot."))).examine shouldBe Some("It's a pot.")
      }

      "is empty if the game has none, or none with a letter in it" in {
        readOne(Definition(1)).examine shouldBe None
        readOne(Definition(1, examine = Some("."))).examine shouldBe None
      }
    }

    "slots" - {
      def test(positions: Int*)(expected: Option[EquipmentType]): Assertion =
        readOne(Definition(1, wearPositions = positions.toList)).equipmentType shouldBe expected

      "head" in test(0, 8, 11)(Some(EquipmentType.Head))
      "cape" in test(1)(Some(EquipmentType.Cape))
      "neck" in test(2)(Some(EquipmentType.Neck))
      "weapon" in test(3)(Some(EquipmentType.Weapon))
      "a weapon that covers the shield's slot takes two hands" in test(3, 5)(Some(EquipmentType.TwoHanded))
      "body" in test(4, 6)(Some(EquipmentType.Body))
      "shield" in test(5)(Some(EquipmentType.Shield))
      "legs" in test(7)(Some(EquipmentType.Legs))
      "hands" in test(9)(Some(EquipmentType.Hands))
      "feet" in test(10)(Some(EquipmentType.Feet))
      "ring" in test(12)(Some(EquipmentType.Ring))
      "ammo" in test(13)(Some(EquipmentType.Ammo))
      "none" in test()(None)
      "a position that no slot is for" in List(6, 8, 11, 14, -2).foreach(position => test(position)(None))
    }

    "which items it has" - {
      "leaves out items that the game has removed, and their notes" in {
        read(Definition.noted(id = 1, noteID = 2, name = "Null")*).keySet should contain noneOf (1, 2)
      }

      "keeps items that have no name" in {
        read(Definition(1)).keySet should contain(1)
      }

      "leaves out an item that depends on one the cache doesn't have" in {
        read(Definition(1, notedID = Some(5), notedTemplate = Some(Definition.noteTemplate))).keySet shouldNot contain(1)
      }

      "gives a bank placeholder its template's stacking" in {
        read(
          Definition(1, placeholderID = Some(2)),
          Definition(2, placeholderID = Some(1), placeholderTemplate = Some(3)),
          Definition(3, stackable = 2)
        )(2).stacksInBank shouldBe false
      }
    }

    "refusing data it can't read" - {
      def refusesFiles(index: Array[Byte], items: Array[Byte]): Assertion =
        an[Exception] shouldBe thrownBy(GameItems.read(index, items))

      def refuses(definitions: List[Definition]): Assertion = {
        val files = Definition.toFiles(definitions)
        refusesFiles(files.index, files.items)
      }

      val files = Definition.toFiles(Definition.realistic)

      "a file that's empty, cut short, or something else" in {
        List(Array.empty[Byte], "<html>".getBytes).foreach { bad =>
          refusesFiles(bad, files.items)
          refusesFiles(files.index, bad)
        }
        refusesFiles(files.index.dropRight(20), files.items)
        refusesFiles(files.index, files.items.dropRight(20))
      }

      "items that the index doesn't describe" in {
        val others = Definition.toFiles(Definition.realistic :+ Definition(1))
        refusesFiles(files.index, others.items)
      }

      "an item that's cut short" in {
        // Says that a text follows, and has only the start of a number
        refuses(Definition.realistic :+ Definition(1, unknown = List(97)))
      }

      "too few items with notes" in {
        refuses(Definition.realistic.filterNot(_.id == 10000))
      }

      "notes that don't point back to their items" in {
        // Swaps the notes of enough neighbouring items
        val (swapped, rest) = Definition.realistic.partition(item => item.notedTemplate.nonEmpty && item.id < 10030)
        refuses(rest ++ swapped.map(note => note.copy(notedID = note.notedID.map(_ + 2))))
      }

      "items that have lost their notes, though enough others haven't" in {
        val broken =
          List.tabulate(50)(n => Definition.noted(id = 20000 + 2 * n, noteID = 20001 + 2 * n)).flatten.map {
            case item if item.notedTemplate.isEmpty => item.copy(notedID = None)
            case note => note
          }
        refuses(Definition.realistic ++ broken)
      }
    }

    "fetch" - {
      val listing = LocalArchive.listing
      val index = LocalArchive.indexPath
      val items = LocalArchive.itemsPath

      "reads the newest cache's items" in {
        val files = Definition.toFiles(Definition.realistic :+ Definition(1, examine = Some("It's a pot.")))
        LocalArchive.serving(
          "caches.json" -> List(200 -> listing),
          index -> List(200 -> files.index),
          items -> List(200 -> files.items)
        ) { archive =>
          val fetched = GameItems.fetch(archive)
          fetched.source.name shouldBe "cache 2807 (build 243)"
          fetched.byID(1).examine shouldBe Some("It's a pot.")
        }
      }

      "fails if a file is missing" in {
        val files = Definition.toFiles(Definition.realistic)
        LocalArchive.serving("caches.json" -> List(200 -> listing), index -> List(200 -> files.index)) { archive =>
          an[IllegalStateException] shouldBe thrownBy(GameItems.fetch(archive))
        }
      }

      "names the cache if its items can't be read" in
        LocalArchive.serving(
          "caches.json" -> List(200 -> listing),
          index -> List(200 -> "<html>".getBytes),
          items -> List(200 -> "<html>".getBytes)
        ) { archive =>
          the[IllegalStateException].thrownBy(GameItems.fetch(archive)).getMessage should include("cache 2807")
        }
    }
  }
}
