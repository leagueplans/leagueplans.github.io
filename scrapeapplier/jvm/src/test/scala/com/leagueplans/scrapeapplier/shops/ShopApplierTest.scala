package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.ShopScrape.Finding
import com.leagueplans.common.model.{AcceptedItems, AcceptedShops, ScrapedShop, ShopScrape}
import com.leagueplans.scrapeapplier.items.ItemFiles
import com.leagueplans.scrapeapplier.shops.ShopSamples.*
import io.circe.parser.decode
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import java.util.Comparator
import scala.util.Using

final class ShopApplierTest extends AnyFreeSpec with Matchers {
  private def path(root: Path, names: List[String]): Path = names.foldLeft(root)(_.resolve(_))
  private def read(root: Path, names: List[String]): String = Files.readString(path(root, names))
  private def exists(root: Path, names: List[String]): Boolean = Files.exists(path(root, names))

  private def write(root: Path, names: List[String], contents: String): Unit = {
    Files.createDirectories(path(root, names).getParent)
    Files.writeString(path(root, names), contents): Unit
  }

  private def scrape(root: Path, shops: ScrapedShop*)(regions: String*): Unit =
    write(
      root,
      ShopFiles.scrape,
      ShopScrape(shops.toVector, List(Finding("Places without a region", regions.toList))).asJson.noSpaces
    )

  private def withCheckout(check: Path => Assertion): Assertion = {
    val root = Files.createTempDirectory("shop-applier")
    try {
      write(root, ItemFiles.accepted, AcceptedItems(1, Vector.empty, Map.empty).asJson.noSpaces)
      check(root)
    } finally
      Using.resource(Files.walk(root))(_.sorted(Comparator.reverseOrder[Path]).forEach(Files.delete(_)))
  }

  "ShopApplier" - {
    "starts from nothing, then builds on what it accepted" in withCheckout { root =>
      scrape(root, scraped(10, None, line(1)))("Nowhere")
      ShopApplier(root) shouldBe empty
      decode[AcceptedShops](read(root, ShopFiles.accepted)) shouldBe
        Right(AcceptedShops(2, Vector(shop(1, 10, None, line(1))), Map.empty))
      read(root, ShopFiles.report) should include("Nowhere")
      exists(root, ShopFiles.scrape) shouldBe false
      exists(root, ShopFiles.leftovers) shouldBe false

      // Finds another shop instead, and one new place
      scrape(root, scraped(20, None, line(1)))("Nowhere", "Elsewhere")
      ShopApplier(root) shouldBe empty
      decode[AcceptedShops](read(root, ShopFiles.accepted)) shouldBe
        Right(AcceptedShops(3, Vector(shop(1, 10, None, line(1)), shop(2, 20, None, line(1))), Map.empty))
      read(root, ShopFiles.report) should (include("Elsewhere") and not include "Nowhere")
      read(root, ShopFiles.leftovers) should include("Shop 10")
    }

    "writes the same files again if nothing changed" in withCheckout { root =>
      def files: List[String] = List(ShopFiles.accepted, ShopFiles.findings).map(read(root, _))

      scrape(root, scraped(10, None, line(1)))("Nowhere")
      ShopApplier(root)
      val first = files
      scrape(root, scraped(10, None, line(1)))("Nowhere")
      ShopApplier(root) shouldBe empty
      files shouldBe first
    }

    "changes no shops if there are problems" in withCheckout { root =>
      scrape(root)()
      ShopApplier(root) shouldBe List("The scrape found no shops")
      exists(root, ShopFiles.accepted) shouldBe false
      exists(root, ShopFiles.scrape) shouldBe true
      read(root, ShopFiles.report) should include("The scrape found no shops")
    }
  }
}
