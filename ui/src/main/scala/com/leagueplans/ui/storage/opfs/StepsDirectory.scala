package com.leagueplans.ui.storage.opfs

import com.leagueplans.codec.Encoding
import com.leagueplans.ui.model.plan.{Step, StepDetails}
import com.leagueplans.ui.storage.opfs.StepsDirectory.*
import com.leagueplans.uicommon.utils.airstream.EventStreamOps.{andThen, safeSequence}
import com.leagueplans.uicommon.wrappers.opfs.{DirectoryHandleLike, FileSystemError}
import com.raquo.airstream.core.EventStream

import scala.util.chaining.scalaUtilChainingOps

object StepsDirectory {
  private def toFileName(id: Step.ID): String =
    s"$id.bin"
  
  private def toStepID(fileName: String): Step.ID =
    Step.ID.fromString(fileName.takeWhile(_ != '.'))
}

final class StepsDirectory[T : DirectoryHandleLike](underlying: T) {
  def write(step: Step): EventStream[Either[FileSystemError, ?]] =
    underlying.replaceFileContent(toFileName(step.id), step.details)
  
  def write(steps: Iterable[Step]): EventStream[Either[FileSystemError, ?]] =
    EventStream
      .safeSequence(steps.map(write).toSeq)
      .map(results =>
        results
          .collectFirst { case l @ Left(_) => l }
          .getOrElse(Right(()))
      )
  
  def remove(id: Step.ID): EventStream[Either[FileSystemError.UnexpectedFileSystemError, ?]] =
    underlying.removeFile(toFileName(id))

  def remove(ids: Iterable[Step.ID]): EventStream[Either[FileSystemError.UnexpectedFileSystemError, ?]] =
    EventStream
      .safeSequence(ids.map(remove).toSeq)
      .map(results =>
        results
          .collectFirst { case l @ Left(_) => l }
          .getOrElse(Right(()))
      )

  def read(id: Step.ID): EventStream[Either[FileSystemError, Step]] =
    underlying
      .read[StepDetails](toFileName(id))
      .map(_.map(Step(id, _)))
  
  /** Reads the steps concurrently, calling `onRead` as each one finishes */
  def read(
    ids: Iterable[Step.ID],
    onRead: () => Unit
  ): EventStream[Either[FileSystemError, Map[Step.ID, Step]]] = {
    val zero: Either[FileSystemError, Map[Step.ID, Step]] = Right(Map.empty)

    ids
      .map(id => read(id).map { result => onRead(); id -> result }).toSeq
      .pipe(EventStream.safeSequence)
      .map(_.foldLeft(zero) { case (maybeAcc, (stepID, maybeStep)) =>
        for {
          acc <- maybeAcc
          step <- maybeStep
        } yield acc + (stepID -> step)
      })
  }

  /** The steps that have a file, without reading any */
  def list(): EventStream[Either[FileSystemError, Set[Step.ID]]] =
    listFiles().map(_.map(_.map(toStepID).toSet))

  /** @param includeDamaged whether steps that can't be parsed are included, as the bytes their files
    *                       hold. A file that the browser can't read at all is then a failure, so that
    *                       no step goes missing without a word. Otherwise, both are left out. */
  def fetch(includeDamaged: Boolean): EventStream[Either[FileSystemError, Map[Step.ID, Encoding]]] =
    listFiles().andThen(fileNames =>
      fileNames
        .map(fileName => EncodedFile.read(underlying, fileName, includeDamaged).map(toStepID(fileName) -> _))
        .pipe(EventStream.safeSequence)
        .map { results =>
          val failure = results.collectFirst { case (_, Left(error)) => error }
          val steps = results.collect { case (id, Right(encoding)) => id -> encoding }.toMap
          failure.filter(_ => includeDamaged).toLeft(steps)
        }
    )

  /** The files that hold steps. Browsers can leave behind files of their own from interrupted writes,
    * such as Chrome's "<id>.bin.tmp.crswap". */
  private def listFiles(): EventStream[Either[FileSystemError, List[String]]] =
    underlying.listFiles().map(_.map(_.filter(fileName => fileName == toFileName(toStepID(fileName)))))
}
