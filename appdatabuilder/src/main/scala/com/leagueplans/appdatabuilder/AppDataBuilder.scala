package com.leagueplans.appdatabuilder

import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, ItemChangeset}
import com.leagueplans.scrapeapplier.items.{ApplyPreview, IDMap, ItemFiles, LinePerEntryPrinter, OutputResolver, ReviewDecisions}
import io.circe.parser.decode

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.IteratorHasAsScala
import scala.util.Using

/** Works out the item data that the app loads from a checkout of the game-data repository, which
  * holds only the accepted data. */
object AppDataBuilder {
  final case class AppData(items: String, retiredItems: String)

  /** Takes the checkout and the directory to write to. The build runs it: see `gameData` in
    * build.sbt. */
  def main(args: Array[String]): Unit = {
    val Array(checkout, output) = args.map(Path.of(_))

    build(checkout) match {
      case Left(problems) =>
        throw IllegalStateException(problems.mkString(s"The app can't be built from the items in $checkout:\n", "\n", ""))
      case Right(data) =>
        Files.createDirectories(output)
        Files.write(output.resolve("items.json"), data.items.getBytes(StandardCharsets.UTF_8))
        Files.write(output.resolve("retiredItems.json"), data.retiredItems.getBytes(StandardCharsets.UTF_8)): Unit
    }
  }

  /** @return what's wrong with the accepted data, if it would give the app something broken */
  def build(checkout: Path): Either[List[String], AppData] = {
    decode[AcceptedItems](Files.readString(resolve(checkout, ItemFiles.accepted)))
      .left
      .map(error => List(s"items.json could not be understood: ${error.getMessage}"))
      .flatMap { accepted =>
        val problems = sharedInfoboxes(accepted) ++ check(accepted) ++ missingIcons(accepted, resolve(checkout, ItemFiles.icons))

        Either.cond(
          problems.isEmpty,
          AppData(
            items = LinePerEntryPrinter.print(AppItems.items(accepted)),
            retiredItems = LinePerEntryPrinter.print(AppItems.retiredItems(accepted))
          ),
          problems
        )
      }
  }

  /** Applying a scrape keeps one item for each infobox, so the others would be lost without a word */
  private def sharedInfoboxes(accepted: AcceptedItems): List[String] =
    accepted.items.groupBy((key, _, _) => key).toList.collect {
      case (key, holders) if holders.size > 1 =>
        s"Items ${holders.map((_, id, _) => id: Int).sorted.mkString(", ")} are all from the same infobox, on page ${key.pageID}"
    }.sorted

  /** The same checks as when a scrape is applied, for one that found no changes */
  private def check(accepted: AcceptedItems): List[String] = {
    val idMap = IDMap.from(accepted)
    val unchanged = OutputResolver.resolve(ItemChangeset.empty, idMap, accepted.data, accepted.retired, noDecisions)
    ApplyPreview.from(ItemChangeset.empty, idMap, accepted.data, noDecisions, unchanged).problems
  }

  private val noDecisions: ReviewDecisions =
    ReviewDecisions(Map.empty, Set.empty)

  /** Icons that the app would show as broken. An item that has gone is still shown in the plans that
    * use it, so it needs its icons too. */
  private def missingIcons(accepted: AcceptedItems, icons: Path): List[String] = {
    val gone = accepted.retired.toList.collect { case (id, Retirement.Gone(_, data)) => id -> data }
    val shown = accepted.items.toList.map((_, id, data) => id -> data) ++ gone
    val present = listFiles(icons)

    for {
      (id, data) <- shown.sortBy((id, _) => id: Int)
      image <- data.images.toList
      if !present.contains(s"$id/${image.fileName}")
    } yield s"Item $id has no icon ${image.fileName}"
  }

  private def resolve(checkout: Path, path: List[String]): Path =
    path.foldLeft(checkout)(_.resolve(_))

  /** The files in each directory inside this one, as `directory/file` */
  private def listFiles(root: Path): Set[String] =
    if (Files.isDirectory(root))
      Using.resource(Files.walk(root, 2))(
        _.iterator.asScala.map(root.relativize).filter(_.getNameCount == 2).map(path =>
          s"${path.getName(0)}/${path.getName(1)}"
        ).toSet
      )
    else
      Set.empty
}
