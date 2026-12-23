package com.leagueplans.scrapereviewer.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, Item, ItemChangeset, ItemData}
import com.leagueplans.scrapeapplier.items.{IDMap, ItemFiles}
import com.leagueplans.scrapereviewer.filesystem.PickedDirectory
import io.circe.Decoder
import io.circe.parser.decode
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

object ReviewInputs {
  /** Names the file that failed rather than letting a decoding error surface on its own,
    * since "expected a string" says nothing about which of two files was wrong.
    */
  final case class LoadFailure(path: String, cause: String) extends Exception(s"$path: $cause")

  def load(root: PickedDirectory): Future[ReviewInputs] =
    for {
      _ <- refuseIfApplied(root)
      changeset <- read[ItemChangeset](root, ItemFiles.changeset)
      accepted <- read[AcceptedItems](root, ItemFiles.accepted)
      // Sorted here as well as by the scraper, for changesets written before it sorted.
    } yield ReviewInputs(changeset.sorted, IDMap.from(accepted), accepted.data, accepted.retired)

  /** Retires the changeset once everything it implies has been written.
    *
    * Left in place, a reload would offer the same review again with every answer restored,
    * and applying it again is the natural next click once the success message has gone.
    * Renamed rather than deleted, so what was applied can still be looked at.
    */
  def markApplied(root: PickedDirectory): Future[Unit] =
    for {
      contents <- root.readText(ItemFiles.changeset*)
      _ <- root.writeText(contents, ItemFiles.appliedChangeset*)
      _ <- root.delete(ItemFiles.changeset*)
      _ <- ReviewProgress.clear(root)
    } yield ()

  // Only when the changeset itself is missing. A new scrape unpacked into the same place
  // brings a fresh changeset.json and may leave the old marker behind, and that must still
  // load.
  private def refuseIfApplied(root: PickedDirectory): Future[Unit] =
    root.fileExists(ItemFiles.changeset*).zip(root.fileExists(ItemFiles.appliedChangeset*)).flatMap {
      case (false, true) =>
        Future.failed(
          LoadFailure(
            ItemFiles.changeset.mkString("/"),
            "has already been applied. Run a new scrape to review anything further."
          )
        )
      case _ =>
        Future.unit
    }

  private def read[T : Decoder](root: PickedDirectory, path: List[String]): Future[T] = {
    val name = path.mkString("/")

    root
      .readText(path*)
      .recoverWith { case error =>
        Future.failed(LoadFailure(name, s"could not be read (${error.getMessage})"))
      }
      .flatMap(contents =>
        decode[T](contents).fold(
          error => Future.failed(LoadFailure(name, s"could not be understood (${error.getMessage})")),
          Future.successful
        )
      )
  }
}

final case class ReviewInputs(
  changeset: ItemChangeset,
  idMap: IDMap,
  baseline: Vector[(InfoboxKey, ItemData)],
  retired: Map[Item.ID, AcceptedItems.Retirement]
) {
  /** The reimaged items worth looking at: those whose icons show a different picture, rather
    * than ones merely re-uploaded to the wiki. The rest are still applied.
    */
  lazy val redrawn: List[(InfoboxKey, NonEmptyList[ItemData.Image])] =
    changeset.redrawn(baseline.toMap)
}
