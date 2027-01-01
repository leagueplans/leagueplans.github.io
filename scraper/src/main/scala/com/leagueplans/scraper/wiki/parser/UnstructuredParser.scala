package com.leagueplans.scraper.wiki.parser

import org.parboiled2.*

final class UnstructuredParser(val input: ParserInput) extends Parser with ControlCharacters {
  def parseRoot: Rule1[Term.Unstructured] =
    rule(
      capture(oneOrMore(!rootControlChar ~ ANY)) ~> Term.Unstructured.apply
    )

  def parseNested: Rule1[Term.Unstructured] =
    rule(
      capture(oneOrMore(!nestedControlChar ~ ANY)) ~> Term.Unstructured.apply
    )

  private def rootControlChar: Rule0 =
    rule(commentStart | functionStart | headerStart | linkStart | templateStart)

  private def nestedControlChar: Rule0 =
    rule(rootControlChar | functionArgSeparator | functionEnd | templateSeparator | templateEnd)
}
