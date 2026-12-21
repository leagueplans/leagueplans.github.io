package com.leagueplans.scraper.wiki.parser

import com.leagueplans.scraper.wiki.model.PageDescriptor
import org.parboiled2.*

final class LinkParser(val input: ParserInput) extends Parser with ControlCharacters {
  def parse: Rule1[Term.Link] =
    rule(
      pageName ~ optional(linkSeparator ~ text) ~ linkEnd ~> (
        (pageName: String, text: Option[String]) =>
          // Blank text, such as a category link's blank sort key, is the same as none
          Term.Link(PageDescriptor.Name.from(pageName), text.map(_.trim).filter(_.nonEmpty).getOrElse(pageName.trim))
      )
    )

  private def pageName: Rule1[String] =
    rule(capture(oneOrMore(nonPageNameEndChar)))

  private def nonPageNameEndChar: Rule0 =
    rule(!(linkSeparator | linkEnd) ~ ANY)

  private def text: Rule1[String] =
    rule(capture(zeroOrMore(nonLinkEndChar)))

  private def nonLinkEndChar: Rule0 =
    rule(!linkEnd ~ ANY)
}
