package com.leagueplans.scrapereviewer.items

import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal
import com.leagueplans.scrapeapplier.items.{IDMap, ReviewDecisions}
import com.leagueplans.scrapereviewer.filesystem.PickedDirectory
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.circe.parser.decode
import io.circe.syntax.EncoderOps
import org.scalajs.dom.console
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

/** Keeps the reviewer's answers between sittings.
  *
  * A scrape after a long gap can hold hundreds of removals, each needing a judgement, and
  * losing all of that to a closed tab would make the work unapproachable. Stored in the
  * checkout rather than in browser storage, so there is no hidden state to wonder about.
  *
  * It isn't part of the dump, so answers that were never applied are still there when a
  * newer scrape is unpacked. [[load]] only restores the ones that still make sense.
  */
object ReviewProgress {
  private val path = List("tmp", "review-progress.json")

  /** Forgets every answer, once they have been applied and there is nothing left to resume. */
  def clear(root: PickedDirectory): Future[Unit] =
    root.delete(path*)

  // Written as pairs rather than a map: InfoboxKey is a structure, and JSON object keys are
  // strings.
  private final case class Saved(
    removals: List[(InfoboxKey, Option[Removal])],
    rejectedModifications: List[InfoboxKey]
  )

  private given Codec[Removal] = deriveCodec
  private given Codec[Saved] = deriveCodec

  /** Whatever was saved and still applies, or a fresh set of answers if there is nothing to
    * read.
    *
    * Anything unreadable is discarded rather than reported: it is progress through a
    * review, not data, and starting over is a far smaller loss than being unable to start
    * at all.
    */
  def load(root: PickedDirectory, changeset: ItemChangeset, idMap: IDMap): Future[ReviewDecisions] =
    root
      .readText(path*)
      .map(restore(_, changeset, idMap))
      .recover { case _ => ReviewDecisions.from(changeset) }

  private[items] def restore(contents: String, changeset: ItemChangeset, idMap: IDMap): ReviewDecisions = {
    val fresh = ReviewDecisions.from(changeset)

    decode[Saved](contents).fold(
      error => {
        console.warn(s"Ignoring unreadable review progress: ${error.getMessage}")
        fresh
      },
      saved => {
        val added = changeset.added.map(_._1).toSet
        val accepted = idMap.ids

        ReviewDecisions(
          // Only keys this changeset actually has. A saved answer for something no
          // longer in it would never be shown, and would block applying forever.
          removals =
            fresh.removals ++ saved.removals.collect {
              case (key, Some(removal)) if fresh.removals.contains(key) && stillPossible(removal, added, accepted) =>
                key -> Some(removal)
            },
          rejectedModifications = saved.rejectedModifications.toSet
        )
      }
    )
  }

  /** Whether what the answer points at still exists. Moving an item to a page that this
    * changeset doesn't add would take it out of the accepted data with nothing in its place.
    */
  private def stillPossible(removal: Removal, added: Set[InfoboxKey], accepted: Set[Item.ID]): Boolean =
    removal match {
      case Removal.MovedTo(page) => added.contains(page)
      case Removal.MergedInto(item) => accepted.contains(item)
      case Removal.Retained | Removal.Gone => true
    }

  def save(root: PickedDirectory, decisions: ReviewDecisions): Future[Unit] =
    root
      .writeText(print(decisions), path*)
      .recover { case error =>
        console.warn(s"Could not save review progress: ${error.getMessage}")
      }

  private[items] def print(decisions: ReviewDecisions): String =
    Saved(decisions.removals.toList, decisions.rejectedModifications.toList).asJson.noSpaces
}

/** Saves answers as they are given, one write at a time.
  *
  * Each save rewrites the whole file, and two clicks in quick succession would otherwise
  * put two writes to it in flight at once. Whichever finished last would win, and that is
  * not necessarily the one holding the newer answers. So a write is only ever started once
  * the previous one has finished, and while one is running only the latest answers are
  * kept — anything older has been superseded and is not worth writing.
  */
final class ProgressSaver(root: PickedDirectory) {
  // Safe as plain vars: the browser runs all of this on a single thread.
  private var writing = false
  private var waiting = Option.empty[ReviewDecisions]

  def save(decisions: ReviewDecisions): Unit =
    if (writing) waiting = Some(decisions)
    else write(decisions)

  private def write(decisions: ReviewDecisions): Unit = {
    writing = true
    // ReviewProgress.save reports its own failures and never fails the future.
    ReviewProgress.save(root, decisions).foreach(_ =>
      waiting match {
        case Some(latest) =>
          waiting = None
          write(latest)
        case None =>
          writing = false
      }
    )
  }
}
