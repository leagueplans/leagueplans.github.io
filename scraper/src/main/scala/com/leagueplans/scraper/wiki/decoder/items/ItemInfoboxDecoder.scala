package com.leagueplans.scraper.wiki.decoder.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.Item
import com.leagueplans.scraper.wiki.decoder.*
import com.leagueplans.scraper.wiki.decoder.TermOps.*
import com.leagueplans.scraper.wiki.model.{ItemInfobox, PageDescriptor, WikiItem}
import com.leagueplans.scraper.wiki.parser.Term

object ItemInfoboxDecoder {
  def decode(obj: Term.Template.Object): DecoderResult[ItemInfobox] =
    for {
      maybeIDs <- obj.decodeOpt("id")(asIDs)
      imageBins <- obj.decode("image")(asImageBins)
      examine <- obj.decode("examine")(_.collapse(_.simplifiedText).as[Term.Unstructured])
      maybeBankable <- obj.decodeOpt("bankable")(_.asBoolean)
      maybeStacksInBank <- obj.decodeOpt("stacksinbank")(_.asBoolean)
      stackable <- obj.decode("stackable")(_.asBoolean)
      maybeNoteable <- obj.decodeOpt("noteable")(asNoteable)
    } yield ItemInfobox(
      maybeIDs.getOrElse(List.empty),
      imageBins,
      examine.raw,
      asBankable(maybeBankable, maybeStacksInBank),
      stackable,
      maybeNoteable.getOrElse(false)
    )

  /** Placeholders editors write in place of an ID the wiki does not know. A blank or missing
    * `id` means the same, and never reaches here. Anything else unreadable still fails, so a
    * new way of writing IDs is noticed rather than read as having none.
    */
  private val unknownIDs = Set("n/a", "undefined")

  private def asIDs(raw: List[Term]): DecoderResult[List[WikiItem.GameID]] =
    raw.as[Term.Unstructured].flatMap {
      case blob if unknownIDs.contains(blob.raw.toLowerCase) => Right(List.empty)
      case blob => asKnownIDs(blob)
    }

  private def asKnownIDs(blob: Term.Unstructured): DecoderResult[List[WikiItem.GameID]] = {
    val ids = blob
      .raw
      .split(',')
      .map(raw => parseID(raw.trim))
      .collect { case Right(id) => id }
      .sortWith {
        case (WikiItem.GameID.Live(id1), WikiItem.GameID.Live(id2)) => id1 < id2
        case (WikiItem.GameID.Beta(id1), WikiItem.GameID.Beta(id2)) => id1 < id2
        case (WikiItem.GameID.Historic(id1), WikiItem.GameID.Historic(id2)) => id1 < id2
        case (_: WikiItem.GameID.Live, _) => true
        case (_, _: WikiItem.GameID.Live) => false
        case (_: WikiItem.GameID.Beta, _: WikiItem.GameID.Historic) => true
        case (_: WikiItem.GameID.Historic, _: WikiItem.GameID.Beta) => false
      }
      .toList

    Either.cond(ids.nonEmpty, ids, left = DecoderException(s"Unexpected format - [${blob.raw}]"))
  }

  private def parseID(raw: String): DecoderResult[WikiItem.GameID] = {
    val (constructor, intPartOfID) =
      if (raw.startsWith("hist"))
        (WikiItem.GameID.Historic(_), raw.drop("hist".length))
      else if (raw.startsWith("beta"))
        (WikiItem.GameID.Beta(_), raw.drop("beta".length))
      else
        (WikiItem.GameID.Live(_), raw)

    intPartOfID
      .toIntOption
      .toRight(left = DecoderException(s"Unexpected format - [$raw]"))
      .map(constructor.apply)
  }

  private def asImageBins(raw: List[Term]): DecoderResult[NonEmptyList[(Item.Image.Bin, PageDescriptor.Name.File)]] =
    raw
      .foldLeft[DecoderResult[List[PageDescriptor.Name.File]]](Right(List.empty)) {
        case (Right(acc), Term.Link(file: PageDescriptor.Name.File, _)) => Right(acc :+ file)
        case (Right(acc), _: Term.Unstructured) => Right(acc)
        case (Right(_), _: Term) => Left(DecoderException("Unexpected term"))
        case (l @ Left(_), _) => l
      }
      .flatMap {
        case Nil =>
          Left(DecoderException("No content"))

        case single :: Nil =>
          Right(NonEmptyList.one((Item.Image.Bin(1), single)))

        case head :: tail =>
          val initial = decodeFloor(head).map(floor => NonEmptyList.one((floor, head)))
          tail.foldLeft(initial)((maybeAcc, file) =>
            for {
              acc <- maybeAcc
              floor <- decodeFloor(file)
            } yield acc :+ (floor, file)
          )
      }

  private def decodeFloor(link: PageDescriptor.Name.File): DecoderResult[Item.Image.Bin] =
    link.raw.split("[ _]").last.toIntOption match {
      case Some(i) => Right(Item.Image.Bin(i))
      case None => Left(DecoderException("Unexpected format"))
    }

  private def asBankable(
    maybeBankable: Option[Boolean],
    maybeStacksInBank: Option[Boolean]
  ): Item.Bankable = {
    if (maybeBankable.getOrElse(true))
      Item.Bankable.Yes(maybeStacksInBank.getOrElse(true))
    else
      Item.Bankable.No
  }

  /** A blank or missing value nearly always turns out to be an item that can't be noted, though the
    * wiki's own guide says that it means one that can.
    */
  private def asNoteable(terms: List[Term]): DecoderResult[Boolean] =
    terms.asOpt[Term.Unstructured].flatMap {
      case Some(term) => term.asBoolean
      case None => Right(false)
    }
}
