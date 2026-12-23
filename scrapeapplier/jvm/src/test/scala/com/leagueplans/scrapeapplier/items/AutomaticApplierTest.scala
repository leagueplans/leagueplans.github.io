package com.leagueplans.scrapeapplier.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, Item, ItemChangeset, ItemData, RetiredItem}
import io.circe.parser.decode
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import java.util.Comparator
import scala.jdk.CollectionConverters.IteratorHasAsScala
import scala.util.Using

final class AutomaticApplierTest extends AnyFreeSpec with Matchers {
  private def key(pageID: Int): InfoboxKey = InfoboxKey(pageID, List.empty)

  private def item(name: String, gameID: Int, bins: Int*): ItemData =
    ItemData(
      gameID = Some(gameID),
      name = name,
      examine = s"It's a $name.",
      images =
        NonEmptyList
          .fromListUnsafe(bins.toList)
          .map(bin => ItemData.Image(Item.Image.Bin(bin), "png", s"$name-$bin", "0123abcd")),
      bankable = Item.Bankable.No,
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  private val bucket = item("Bucket", 100, 1)
  private val spade = item("Spade", 200, 1)
  private val coins = item("Coins", 300, 1, 5)

  private val accepted =
    AcceptedItems(
      nextID = 13,
      Vector((key(1), Item.ID(10), bucket), (key(2), Item.ID(11), spade), (key(3), Item.ID(12), coins)),
      retired = Map(Item.ID(9) -> Retirement.MergedInto(Item.ID(10)))
    )

  private def path(root: Path, names: List[String]): Path = names.foldLeft(root)(_.resolve(_))

  private def write(root: Path, names: List[String], contents: String): Unit = {
    val file = path(root, names)
    Files.createDirectories(file.getParent)
    Files.writeString(file, contents): Unit
  }

  private def read(root: Path, names: List[String]): String = Files.readString(path(root, names))

  private def appIcon(id: Int, name: String): List[String] = ItemFiles.appImages ++ List(id.toString, name)
  private def dumpIcon(pageID: Int, name: String): List[String] = ItemFiles.dumpImages ++ List(pageID.toString, name)

  /** Every file under the root, with what it holds */
  private def snapshot(root: Path): Map[String, String] =
    Using.resource(Files.walk(root))(
      _.iterator.asScala.filter(Files.isRegularFile(_)).map(file => file.toString -> Files.readString(file)).toMap
    )

  private def test(changeset: ItemChangeset, dumped: (Int, String)*)(check: Path => Assertion): Assertion = {
    val root = Files.createTempDirectory("automatic-applier")
    try {
      write(root, ItemFiles.accepted, accepted.asJson.noSpaces)
      write(root, ItemFiles.appItems, "[]")
      write(root, ItemFiles.changeset, changeset.asJson.noSpaces)
      List(10 -> "1.png", 11 -> "1.png", 12 -> "1.png", 12 -> "5.png").foreach((id, name) =>
        write(root, appIcon(id, name), "old")
      )
      dumped.foreach((pageID, name) => write(root, dumpIcon(pageID, name), "new"))
      check(root)
    } finally
      Using.resource(Files.walk(root))(_.sorted(Comparator.reverseOrder[Path]).forEach(Files.delete(_)))
  }

  "AutomaticApplier" - {
    "applies additions, page moves and modifications" in {
      val pail = item("Wooden pail", 100, 1)
      val chisel = item("Chisel", 400, 1)
      val fewerCoins = item("Coins", 300, 1)
      val changeset =
        ItemChangeset.empty.copy(
          added = List(key(20) -> pail, key(21) -> chisel),
          removed = List(key(1) -> bucket),
          modified = List(ItemChangeset.Modified(key(3), coins, fewerCoins.copy(examine = "Lovely money!")))
        )

      test(changeset, 20 -> "1.png", 21 -> "1.png") { root =>
        AutomaticApplier(root).problems shouldBe empty

        val result = decode[AcceptedItems](read(root, ItemFiles.accepted)).toTry.get
        result.nextID shouldBe 14
        result.retired shouldBe accepted.retired
        decode[Vector[RetiredItem]](read(root, ItemFiles.appRetiredItems)) shouldBe
          Right(Vector(RetiredItem.MergedInto(Item.ID(9), into = Item.ID(10))))
        result.ids shouldBe
          Map(key(20) -> Item.ID(10), key(2) -> Item.ID(11), key(3) -> Item.ID(12), key(21) -> Item.ID(13))
        result.data.toMap.apply(key(3)).examine shouldBe "Lovely money!"

        decode[Vector[Item]](read(root, ItemFiles.appItems)).toTry.get.map(item => (item.id: Int, item.name)) shouldBe
          Vector(13 -> "Chisel", 12 -> "Coins", 11 -> "Spade", 10 -> "Wooden pail")

        read(root, appIcon(10, "1.png")) shouldBe "new"
        read(root, appIcon(13, "1.png")) shouldBe "new"
        // Only changed icons are dumped, so the one it still uses stays
        read(root, appIcon(12, "1.png")) shouldBe "old"
        Files.exists(path(root, appIcon(12, "5.png"))) shouldBe false
      }
    }

    "writes a line for each item" in {
      val changeset = ItemChangeset.empty.copy(added = List(key(20) -> item("Chisel", 400, 1)))

      test(changeset, 20 -> "1.png") { root =>
        AutomaticApplier(root)
        List(ItemFiles.accepted, ItemFiles.appItems).foreach(file =>
          read(root, file).linesIterator.count(_.contains("\"name\"")) shouldBe 4
        )
        succeed
      }
    }

    "marks the changeset as applied when nothing is left for a person" in {
      val changeset = ItemChangeset.empty.copy(added = List(key(20) -> item("Chisel", 400, 1)))

      test(changeset, 20 -> "1.png") { root =>
        AutomaticApplier(root)
        Files.exists(path(root, ItemFiles.changeset)) shouldBe false
        decode[ItemChangeset](read(root, ItemFiles.appliedChangeset)) shouldBe Right(changeset)
      }
    }

    "leaves what it can't settle to be reviewed" in {
      val changeset =
        ItemChangeset.empty.copy(
          added = List(key(20) -> item("Chisel", 400, 1)),
          removed = List(key(1) -> bucket)
        )

      test(changeset, 20 -> "1.png") { root =>
        AutomaticApplier(root)
        decode[ItemChangeset](read(root, ItemFiles.changeset)) shouldBe
          Right(ItemChangeset.empty.copy(removed = List(key(1) -> bucket)))
        read(root, appIcon(10, "1.png")) shouldBe "old"

        val before = snapshot(root).removed(path(root, ItemFiles.appliedChangeset).toString)
        AutomaticApplier(root)
        snapshot(root).removed(path(root, ItemFiles.appliedChangeset).toString) shouldBe before
      }
    }

    "writes nothing when an icon is missing" in {
      val changeset = ItemChangeset.empty.copy(added = List(key(20) -> item("Chisel", 400, 1)))

      test(changeset) { root =>
        val before = snapshot(root)
        AutomaticApplier(root).problems shouldBe List("Item 13 would have no icon 1.png")
        snapshot(root) shouldBe before
      }
    }
  }
}
