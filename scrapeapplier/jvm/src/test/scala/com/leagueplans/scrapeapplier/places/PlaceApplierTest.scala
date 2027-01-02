package com.leagueplans.scrapeapplier.places

import com.leagueplans.common.model.{Place, PlaceScrape}
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import java.util.Comparator
import scala.util.Using

final class PlaceApplierTest extends AnyFreeSpec with Matchers {
  private def path(root: Path, names: List[String]): Path = names.foldLeft(root)(_.resolve(_))
  private def read(root: Path, names: List[String]): String = Files.readString(path(root, names))
  private def exists(root: Path, names: List[String]): Boolean = Files.exists(path(root, names))

  private def write(root: Path, names: List[String], contents: String): Unit = {
    Files.createDirectories(path(root, names).getParent)
    Files.writeString(path(root, names), contents): Unit
  }

  private def places(count: Int): Vector[Place] =
    Vector.tabulate(count)(i => Place(s"Place $i", x = i, y = 3200, plane = 0, Place.Kind.Local))

  private def withCheckout(accepted: Vector[Place], scraped: Vector[Place])(check: Path => Assertion): Assertion = {
    val root = Files.createTempDirectory("place-applier")
    try {
      write(root, PlaceFiles.accepted, accepted.asJson.noSpaces)
      write(root, PlaceFiles.scrape, PlaceScrape(scraped, List("Mor Ul Rek")).asJson.noSpaces)
      check(root)
    } finally
      Using.resource(Files.walk(root))(_.sorted(Comparator.reverseOrder[Path]).forEach(Files.delete(_)))
  }

  "PlaceApplier" - {
    "accepts what was scraped, with a line for each place" in withCheckout(places(1), places(2)) { root =>
      PlaceApplier(root) shouldBe empty
      read(root, PlaceFiles.accepted) shouldBe
        """[
          |{"name":"Place 0","x":0,"y":3200,"plane":0,"kind":"Local"},
          |{"name":"Place 1","x":1,"y":3200,"plane":0,"kind":"Local"}
          |]
          |""".stripMargin.replace("\r\n", "\n")
      read(root, PlaceFiles.report) should (include("Place 1") and include("Mor Ul Rek"))
      exists(root, PlaceFiles.scrape) shouldBe false
      exists(root, PlaceFiles.appliedScrape) shouldBe true
    }

    "accepts a scrape that lost a tenth of the places" in withCheckout(places(20), places(18)) { root =>
      PlaceApplier(root) shouldBe empty
    }

    "changes no places if the scrape lost more" in withCheckout(places(20), places(17)) { root =>
      val before = read(root, PlaceFiles.accepted)
      val problem = "The scrape found only 17 places, and there are 20 now"
      PlaceApplier(root) shouldBe List(problem)
      read(root, PlaceFiles.accepted) shouldBe before
      read(root, PlaceFiles.report) should include(problem)
      exists(root, PlaceFiles.scrape) shouldBe true
    }
  }
}
