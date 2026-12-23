package com.leagueplans.scrapeapplier.items

import com.leagueplans.common.model.{AcceptedItems, ItemChangeset}
import io.circe.Decoder
import io.circe.parser.decode
import io.circe.syntax.EncoderOps

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import scala.jdk.CollectionConverters.IteratorHasAsScala
import scala.util.Using

/** Applies what [[AutomaticReview]] can settle of a scrape, writing the same files as the review
  * tool would for the same answers.
  *
  * What's left for a person is written back as the changeset, so opening the review tool
  * afterwards offers only that.
  */
object AutomaticApplier {
  final case class Outcome(report: String, problems: List[String])

  /** Writes nothing if there are problems. */
  def apply(root: Path): Outcome = {
    val changeset = read[ItemChangeset](resolve(root, ItemFiles.changeset)).sorted
    val accepted = read[AcceptedItems](resolve(root, ItemFiles.accepted))
    val idMap = IDMap.from(accepted)

    val review = AutomaticReview.from(changeset, accepted.data)
    val resolution = OutputResolver.resolve(review.changeset, idMap, accepted.data, accepted.retired, review.decisions)
    val preview = ApplyPreview.from(review.changeset, idMap, accepted.data, review.decisions, resolution)
    val checked =
      preview.copy(problems =
        preview.problems ++ missingImages(root, resolution) ++ retirements(accepted, resolution)
      )

    if (checked.isSafe)
      write(root, review, resolution)

    Outcome(AutomaticReviewReport.format(review, checked), checked.problems)
  }

  /** Icons that are in neither the dump nor the app, which the app would show as broken. */
  private def missingImages(root: Path, resolution: OutputResolver.Resolution): List[String] =
    resolution.imagesToCopy.flatMap { copy =>
      val available = listFiles(source(root, copy)) ++ listFiles(destination(root, copy))
      copy
        .images
        .toList
        .map(_.fileName)
        .filterNot(available.contains)
        .map(name => s"Item ${copy.to} would have no icon $name")
    }

  /** The rules never retire an item, so nothing here can delete one's icons. Were that to
    * change, this would have to as well. */
  private def retirements(accepted: AcceptedItems, resolution: OutputResolver.Resolution): List[String] =
    (resolution.retired.keySet -- accepted.retired.keySet)
      .toList
      .sortBy(id => id: Int)
      .map(id => s"Item $id would be retired, which takes a person")

  /** In the same order as the review tool, and for the same reason: until the accepted items are
    * written, a run that failed partway can be repeated. */
  private def write(root: Path, review: AutomaticReview, resolution: OutputResolver.Resolution): Unit = {
    resolution.imagesToCopy.foreach(copyImages(root, _))
    writeText(resolve(root, ItemFiles.appItems), LinePerEntryPrinter.print(resolution.items))
    writeText(resolve(root, ItemFiles.appRetiredItems), LinePerEntryPrinter.print(resolution.retiredItems))
    writeText(resolve(root, ItemFiles.accepted), LinePerEntryPrinter.print(resolution.accepted))

    val changeset = resolve(root, ItemFiles.changeset)
    Files.move(changeset, resolve(root, ItemFiles.appliedChangeset), StandardCopyOption.REPLACE_EXISTING)
    if (!review.remaining.isEmpty)
      writeText(changeset, review.remaining.asJson.noSpaces)
  }

  private def copyImages(root: Path, copy: OutputResolver.ImageCopy): Unit = {
    val from = source(root, copy)
    val to = Files.createDirectories(destination(root, copy))
    val wanted = copy.images.toList.map(_.fileName).toSet

    listFiles(from)
      .intersect(wanted)
      .foreach(name => Files.copy(from.resolve(name), to.resolve(name), StandardCopyOption.REPLACE_EXISTING))

    // Left behind by quantities that no longer have an icon of their own
    listFiles(to).diff(wanted).foreach(name => Files.delete(to.resolve(name)))
  }

  private def source(root: Path, copy: OutputResolver.ImageCopy): Path =
    resolve(root, ItemFiles.dumpImages ++ ItemChangeset.imageDirectory(copy.from).split('/'))

  private def destination(root: Path, copy: OutputResolver.ImageCopy): Path =
    resolve(root, ItemFiles.appImages :+ copy.to.toString)

  private def listFiles(directory: Path): Set[String] =
    if (Files.isDirectory(directory))
      Using.resource(Files.list(directory))(
        _.iterator.asScala.filter(Files.isRegularFile(_)).map(_.getFileName.toString).toSet
      )
    else
      Set.empty

  private def resolve(root: Path, path: List[String]): Path =
    path.foldLeft(root)(_.resolve(_))

  private def read[T : Decoder](path: Path): T =
    decode[T](Files.readString(path)).fold(
      error => throw IllegalStateException(s"$path could not be understood", error),
      identity
    )

  private def writeText(path: Path, text: String): Unit =
    Files.write(path, text.getBytes(StandardCharsets.UTF_8)): Unit
}
