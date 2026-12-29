package com.leagueplans.scraper.wiki.decoder.shops

/** Turns where the wiki says a shop is into plain names */
object PlaceNameDecoder {
  /** A floor in both numbering systems, of which only the reader's is shown */
  private val floor =
    """(?s)<span class="floornumber"><span class="floornumber-gb">(.*?)<sup class="floornumber-help.*?<span class="floornumber-us.*?&#93;</sup></span></span>""".r
  private val numberedFloor = """(\d+)\w* floor""".r
  private val link = """\[\[(?:[^\]|]*\|)?([^\]]*)\]\]""".r
  private val tag = "<[^>]*>".r
  private val bullet = "•"

  // Stand in for the brackets around a floor while the name is put in order
  private val floorAtStart = """(?i)^(?:the )?⟨(.*?)⟩ of (?:the )?(.*)$""".r
  private val floorAtEnd = """^(.*?),? \(?⟨(.*?)⟩\)?$""".r

  /** @return each of the places, as the wiki sometimes lists several as one, with floors in British
    *         numbering, such as "Grand Tree, floor 1" */
  def decode(wikitext: String): List[String] =
    entities(tag.replaceAllIn(link.replaceAllIn(floors(wikitext), m => quoted(m.group(1))), ""))
      .replace("'''", "")
      .split(bullet)
      .toList
      .map(_.replaceAll("\\s+", " ").trim.stripSuffix("."))
      .filter(_.nonEmpty)
      .map {
        case floorAtStart(floor, place) => s"$place, ${floorName(floor)}"
        case floorAtEnd(place, floor) => s"$place, ${floorName(floor)}"
        case place => place
      }

  /** Whether some of the wiki's formatting is still there */
  def hasFormatting(name: String): Boolean =
    name.exists("<>[]{}⟨⟩&*|".contains(_))

  private def floors(wikitext: String): String =
    floor.replaceAllIn(wikitext, m => quoted(s"⟨${entities(tag.replaceAllIn(m.group(1), ""))}⟩"))

  private def floorName(floor: String): String =
    floor match {
      case numberedFloor(number) => s"floor $number"
      case other => other.toLowerCase
    }

  private def entities(text: String): String =
    text.replace("&nbsp;", " ").replace("&bull;", bullet).replace("&#39;", "'").replace("&amp;", "&")

  private def quoted(replacement: String): String =
    scala.util.matching.Regex.quoteReplacement(replacement)
}
