package com.leagueplans.ui.dom.plans

import scala.scalajs.js

/** What counts as a plan's name when the user types one */
object PlanName {
  /** The name to use for what the user typed, if it's usable. Surrounding whitespace is dropped,
    * and a name can't be empty.
    */
  def clean(typed: String): Option[String] =
    Some(typed.trim).filter(_.nonEmpty)

  /** Whether typing `typed` renames the plan, as opposed to leaving it as it is */
  def isChange(typed: String, current: String): Boolean =
    clean(typed).exists(_ != current)

  /** Whether `typed` is the plan's name, as asked for before deleting it. Case and surrounding
    * whitespace don't matter, so that pasting the name in from elsewhere works. Nor does how the
    * words are spaced, as the page shows two spaces as one, and a no-break space as any other. Nor do
    * characters that look alike, such as a curly apostrophe and a straight one, as it's hard to see why
    * the name would be refused.
    */
  def matches(typed: String, name: String): Boolean =
    simplify(typed).equalsIgnoreCase(simplify(name))

  private def simplify(text: String): String =
    withPlainSpaces(withPlainPunctuation(withJoinedAccents(text)))

  /** A letter with an accent can also be saved as the letter, then the accent. Scala.js has no
    * java.text.Normalizer. */
  private def withJoinedAccents(text: String): String =
    text.asInstanceOf[js.Dynamic].normalize("NFC").asInstanceOf[String]

  private def withPlainPunctuation(text: String): String =
    text.map {
      // Curly single quotes, including the low and reversed ones
      case char if char >= '\u2018' && char <= '\u201b' => '\''
      // The same for double quotes
      case char if char >= '\u201c' && char <= '\u201f' => '"'
      // Hyphens and dashes of every length, and the minus sign
      case char if (char >= '\u2010' && char <= '\u2015') || char == '\u2212' => '-'
      case char => char
    }

  private def withPlainSpaces(text: String): String =
    text
      .map(char => if (char.isWhitespace || char.isSpaceChar) ' ' else char)
      .split(' ')
      .filter(_.nonEmpty)
      .mkString(" ")
}
