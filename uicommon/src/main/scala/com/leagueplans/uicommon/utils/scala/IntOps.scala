package com.leagueplans.uicommon.utils.scala

object IntOps {
  private val withThousands = """([^\d,.]*[1-9]\d{0,2})((?:,\d{3})+)((?:[^\d,][^,]*)?)""".r

  /** The text of a number without its commas, or None if they don't all mark thousands, as in "17,5",
    * which many countries write for 17.5. What's around the number is kept, as in "+1,250.5k". */
  def withoutCommas(text: String): Option[String] =
    text match {
      case plain if !plain.contains(',') => Some(plain)
      case withThousands(start, thousands, rest) => Some(s"$start${thousands.replace(",", "")}$rest")
      case _ => None
    }

  extension (self: Long) {
    /** The number with thousands separators, such as 12,345 */
    def withCommas: String =
      String.format("%,d", self)
  }

  extension (self: Int) {
    /** The number with thousands separators, such as 12,345 */
    def withCommas: String =
      String.format("%,d", self)

    /** The number as a position, such as 1st, 2nd, 13th or 1,002nd */
    def ordinal: String = {
      val suffix =
        if (self % 100 >= 11 && self % 100 <= 13) "th"
        else self % 10 match {
          case 1 => "st"
          case 2 => "nd"
          case 3 => "rd"
          case _ => "th"
        }
      s"${self.withCommas}$suffix"
    }
  }
}
