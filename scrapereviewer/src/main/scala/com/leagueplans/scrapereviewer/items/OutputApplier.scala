package com.leagueplans.scrapereviewer.items

import com.leagueplans.scrapeapplier.items.{ItemFiles, LinePerEntryPrinter, OutputResolver}
import com.leagueplans.scrapereviewer.filesystem.PickedDirectory
import com.leagueplans.uicommon.utils.dom.DOMException
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future

object OutputApplier {
  /** Writes everything the review decided, then marks the changeset as spent.
    *
    * The order is what makes a failure partway safe to retry.
    *
    * Images go first. They are the part most likely to fail — a directory missing from the
    * dump, a file the browser will not read — and until the JSON is rewritten it still
    * describes the state the assets were in before any of this started.
    *
    * The accepted items go last. Retiring an item takes it and its ID out of them, and both
    * what is retired and the icons to delete are worked out from which IDs they still hold.
    * So until they are written, a retry recomputes exactly what the failed attempt would have
    * written.
    *
    * `report` hears what is being written as it happens. The first Apply after a long gap
    * copies well over a thousand icon folders one at a time, which without it looks the
    * same as having stalled.
    */
  def apply(
    root: PickedDirectory,
    resolution: OutputResolver.Resolution,
    report: String => Unit
  ): Future[Unit] = {
    val copies = resolution.imagesToCopy
    val deletions = resolution.imagesToDelete

    for {
      _ <- sequentially(copies.zipWithIndex) { (copy, index) =>
        report(f"Writing icons: ${index + 1}%,d of ${copies.size}%,d")
        copyImages(root, copy)
      }
      _ <- sequentially(deletions.zipWithIndex) { (id, index) =>
        report(f"Deleting merged items' icons: ${index + 1}%,d of ${deletions.size}%,d")
        root.delete(ItemFiles.icons :+ id.toString*)
      }
      _ = report("Writing the data…")
      _ <- root.writeText(LinePerEntryPrinter.print(resolution.accepted), ItemFiles.accepted*)
      _ <- ReviewInputs.markApplied(root)
    } yield ()
  }

  /** Icons that are in neither the dump nor the checkout, which the app would show as broken. Looked for
    * before anything is written, as the copying takes whatever is there.
    */
  def missingIcons(
    root: PickedDirectory,
    resolution: OutputResolver.Resolution,
    report: String => Unit
  ): Future[List[String]] = {
    val copies = resolution.imagesToCopy

    copies.zipWithIndex.foldLeft(Future.successful(List.empty[String])) { case (previous, (copy, index)) =>
      for {
        missing <- previous
        _ = report(f"Checking icons: ${index + 1}%,d of ${copies.size}%,d")
        dumped <- listFiles(root, copy.source)
        // Most are all in the dump, which saves looking in the checkout
        existing <-
          if (copy.missing(dumped.toSet).isEmpty) Future.successful(List.empty)
          else listFiles(root, copy.destination)
      } yield missing ++ copy.missing((dumped ++ existing).toSet)
    }
  }

  /** Copies an item's images across, then removes any left behind by a bin it no longer
    * has. The dump only carries images that changed, so a file already in place and still
    * wanted is simply left as it is.
    */
  private def copyImages(root: PickedDirectory, copy: OutputResolver.ImageCopy): Future[Unit] = {
    val source = copy.source
    val destination = copy.destination
    val wanted = copy.fileNames

    for {
      _ <- root.createDirectory(destination*)
      available <- listFiles(root, source)
      _ <- sequentially(available.filter(wanted.contains))(name =>
        root.readBytes(source :+ name*).flatMap(root.writeBytes(_, destination :+ name*))
      )
      present <- root.listFiles(destination*)
      _ <- sequentially(present.filterNot(wanted.contains))(name =>
        root.delete(destination :+ name*)
      )
    } yield ()
  }

  /** Nothing, if the folder is missing */
  private def listFiles(root: PickedDirectory, path: List[String]): Future[List[String]] =
    root.listFiles(path*).recover { case DOMException.NotFound(_) => List.empty }

  /** Runs one after another rather than all at once. Each write is a round trip through
    * the browser's file system API, and thousands in flight together is a reliable way to
    * exhaust its handles.
    */
  private def sequentially[A](items: Seq[A])(f: A => Future[Unit]): Future[Unit] =
    items.foldLeft(Future.unit)((previous, item) => previous.flatMap(_ => f(item)))
}
