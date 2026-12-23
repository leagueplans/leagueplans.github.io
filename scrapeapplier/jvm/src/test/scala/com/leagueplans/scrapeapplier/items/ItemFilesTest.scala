package com.leagueplans.scrapeapplier.items

import com.leagueplans.common.model.{AcceptedItems, Item, ItemChangeset, RetiredItem}
import io.circe.Decoder
import io.circe.parser.decode
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}

/** Checks the item data itself, which can be edited by hand */
final class ItemFilesTest extends AnyFreeSpec with Matchers {
  private def read[T : Decoder](path: List[String]): T =
    decode[T](Files.readString(path.foldLeft(Path.of("."))(_.resolve(_)))).toTry.get

  "The item files" - {
    val accepted = read[AcceptedItems](ItemFiles.accepted)
    val idMap = IDMap.from(accepted)
    val decisions = ReviewDecisions(Map.empty, Set.empty)
    val resolution = OutputResolver.resolve(ItemChangeset.empty, idMap, accepted.data, accepted.retired, decisions)

    "hold accepted data that passes the checks for applying a review" in {
      ApplyPreview.from(ItemChangeset.empty, idMap, accepted.data, decisions, resolution).problems shouldBe empty
    }

    "give the app the items, and the retired ones, that the accepted data does" in {
      read[Vector[Item]](ItemFiles.appItems) shouldBe resolution.items
      read[Vector[RetiredItem]](ItemFiles.appRetiredItems) shouldBe resolution.retiredItems
    }
  }
}
