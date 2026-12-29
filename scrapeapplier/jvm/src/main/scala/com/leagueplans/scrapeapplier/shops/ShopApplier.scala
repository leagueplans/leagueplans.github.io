package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.ShopScrape.Finding
import com.leagueplans.common.model.{AcceptedItems, AcceptedShops, ShopScrape}
import com.leagueplans.scrapeapplier.items.{ItemFiles, LinePerEntryPrinter}
import io.circe.Decoder
import io.circe.parser.decode

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}

/** Accepts a scrape of the shops, as far as [[ShopUpdate]] can without a person */
object ShopApplier {
  /** Takes a checkout of the game-data repository, and describes what it did there. It changes no
    * shops if there are problems.
    *
    * @return the problems
    */
  def apply(root: Path): List[String] = {
    val scrape = read[ShopScrape](resolve(root, ShopFiles.scrape))
    val items = read[AcceptedItems](resolve(root, ItemFiles.accepted))
    // There are none before the first scrape
    val accepted = readIfPresent[AcceptedShops](resolve(root, ShopFiles.accepted)).getOrElse(AcceptedShops.empty)
    val oldFindings = readIfPresent[List[Finding]](resolve(root, ShopFiles.findings)).getOrElse(List.empty)

    val update = ShopUpdate.from(accepted, scrape.shops)
    val problems =
      Option.when(scrape.shops.isEmpty)("The scrape found no shops").toList ++ ShopChecks.problems(update.accepted)
    val names = items.items.map((_, id, data) => id -> data.name).toMap
    val report =
      ShopReport(update, newFindings(oldFindings, scrape.findings), problems, id => names.getOrElse(id, s"item $id"))

    if (problems.isEmpty) {
      writeText(resolve(root, ShopFiles.accepted), LinePerEntryPrinter.print(update.accepted))
      writeText(resolve(root, ShopFiles.findings), LinePerEntryPrinter.print(scrape.findings))
      Files.move(
        resolve(root, ShopFiles.scrape),
        resolve(root, ShopFiles.appliedScrape),
        StandardCopyOption.REPLACE_EXISTING
      ): Unit
    }

    writeText(resolve(root, ShopFiles.report), report.full)
    report.leftovers match {
      case Some(leftovers) => writeText(resolve(root, ShopFiles.leftovers), leftovers)
      case None => Files.deleteIfExists(resolve(root, ShopFiles.leftovers)): Unit
    }
    problems
  }

  private def newFindings(old: List[Finding], found: List[Finding]): List[Finding] = {
    val known = old.map(finding => finding.title -> finding.entries.toSet).toMap
    found
      .map(finding => finding.copy(entries = finding.entries.filterNot(known.getOrElse(finding.title, Set.empty).contains)))
      .filter(_.entries.nonEmpty)
  }

  private def resolve(root: Path, path: List[String]): Path =
    path.foldLeft(root)(_.resolve(_))

  private def readIfPresent[T : Decoder](path: Path): Option[T] =
    Option.when(Files.exists(path))(read[T](path))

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
