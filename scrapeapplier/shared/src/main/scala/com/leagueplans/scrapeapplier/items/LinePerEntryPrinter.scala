package com.leagueplans.scrapeapplier.items

import io.circe.syntax.EncoderOps
import io.circe.{Encoder, Json}

/** Prints JSON with each entry of a list on a line of its own, so that a change to the item data
  * can be read as a diff.
  *
  * Only the outermost list is split up, or each list directly inside the outermost object. An
  * entry is never split, however long it is.
  */
object LinePerEntryPrinter {
  def print[T : Encoder](data: T): String = {
    val json = data.asJson
    val printed =
      json.asObject match {
        case Some(fields) =>
          lines("{", fields.toList.map((name, value) => s"${name.asJson.noSpaces}:${printValue(value)}"), "}")
        case None =>
          printValue(json)
      }
    s"$printed\n"
  }

  private def printValue(json: Json): String =
    json.asArray match {
      case Some(entries) => lines("[", entries.map(_.noSpaces), "]")
      case None => json.noSpaces
    }

  private def lines(open: String, entries: Seq[String], close: String): String =
    if (entries.isEmpty)
      s"$open$close"
    else
      entries.mkString(s"$open\n", ",\n", s"\n$close")
}
