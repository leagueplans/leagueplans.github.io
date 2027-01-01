package com.leagueplans.scrapeapplier

import java.nio.charset.StandardCharsets

/** The Markdown that reports on a scrape are written in.
  *
  * Anyone can edit the wiki, so its text mustn't be able to mention people, or add links or
  * formatting of its own. GitHub ignores mentions in links and in code, which is where all of it
  * goes.
  */
object ReportMarkdown {
  /** Keeps the report within the size GitHub allows a pull request's description, however much
    * a scrape changed. */
  private val listLimit = 100

  private val textLimit = 200

  private val markdownCharacters = "\\`*_{}[]<>&#|~".toSet
  private val urlCharacters = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "-_.~',:!").toSet

  def section(title: String, explanation: String, lines: List[String]): Option[String] =
    Option.when(lines.nonEmpty) {
      val listed = lines.take(listLimit).map(line => s"- $line")
      val unlisted = Option.when(lines.size > listLimit)(s"- and ${lines.size - listLimit} more")

      (List(s"### $title (${lines.size})", explanation).filter(_.nonEmpty).mkString("\n") ::
        (listed ++ unlisted).mkString("\n") ::
        Nil).mkString("\n\n")
    }

  /** A link to a page on the wiki, or to a part of it */
  def wikiLink(text: String, page: String, anchor: Option[String] = None): String = {
    val fragment = anchor.fold("")(anchor => s"#${encode(anchor)}")
    s"[${escape(shorten(text))}](https://oldschool.runescape.wiki/w/${encode(page)}$fragment)"
  }

  private def escape(text: String): String =
    text.flatMap(char => if (markdownCharacters.contains(char)) s"\\$char" else char.toString)

  def code(text: String): String = {
    val line = shorten(text)
    if (line.isEmpty) "(empty)" else s"`${line.replace('`', '\'')}`"
  }

  private def shorten(text: String): String = {
    val line = text.replaceAll("\\s+", " ").trim
    if (line.length > textLimit) s"${line.take(textLimit)}…" else line
  }

  /** The wiki's own links have underscores for spaces. Everything else that could end the link, or
    * change where it leads, is percent-encoded. */
  private def encode(text: String): String =
    text
      .trim
      .replace(' ', '_')
      .getBytes(StandardCharsets.UTF_8)
      .map(byte => if (urlCharacters.contains(byte.toChar)) byte.toChar.toString else f"%%${byte & 0xff}%02X")
      .mkString
}
