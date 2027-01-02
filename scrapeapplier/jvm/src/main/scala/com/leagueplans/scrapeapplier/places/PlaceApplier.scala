package com.leagueplans.scrapeapplier.places

import com.leagueplans.common.model.{Place, PlaceScrape}
import com.leagueplans.scrapeapplier.items.LinePerEntryPrinter
import io.circe.Decoder
import io.circe.parser.decode

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}

/** Accepts a scrape of the wiki's places, unless it looks incomplete. Nothing refers to a place, so
  * there's nothing else to check. */
object PlaceApplier {
  /** A change to one of the wiki's templates can make the scraper miss places without an error */
  private val leastPercentFound = 90

  /** Takes a checkout of the game-data repository, and describes what it did there. It changes no
    * places if there are problems.
    *
    * @return the problems
    */
  def apply(root: Path): List[String] = {
    val scrape = read[PlaceScrape](resolve(root, PlaceFiles.scrape))
    val accepted = read[Vector[Place]](resolve(root, PlaceFiles.accepted))

    val problems =
      Option.when(scrape.places.size * 100 < accepted.size * leastPercentFound)(
        s"The scrape found only ${scrape.places.size} places, and there are ${accepted.size} now"
      ).toList

    if (problems.isEmpty) {
      writeText(resolve(root, PlaceFiles.accepted), LinePerEntryPrinter.print(scrape.places))
      Files.move(
        resolve(root, PlaceFiles.scrape),
        resolve(root, PlaceFiles.appliedScrape),
        StandardCopyOption.REPLACE_EXISTING
      ): Unit
    }

    writeText(resolve(root, PlaceFiles.report), PlaceReport(accepted, scrape, problems))
    problems
  }

  private def resolve(root: Path, path: List[String]): Path =
    path.foldLeft(root)(_.resolve(_))

  private def read[T : Decoder](path: Path): T =
    decode[T](Files.readString(path)).fold(
      error => throw IllegalStateException(s"$path could not be understood", error),
      identity
    )

  private def writeText(path: Path, text: String): Unit = {
    Files.createDirectories(path.getParent)
    Files.write(path, text.getBytes(StandardCharsets.UTF_8)): Unit
  }
}
