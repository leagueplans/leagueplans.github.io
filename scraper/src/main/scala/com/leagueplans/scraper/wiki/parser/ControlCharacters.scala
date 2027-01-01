package com.leagueplans.scraper.wiki.parser

import org.parboiled2.{CharPredicate, Parser, Rule0}

/** Whitespace is skipped after a character where it means nothing. It's kept where it's part of the
  * text that follows, which is in a link and after the end of anything.
  */
trait ControlCharacters { self: Parser =>
  final protected def templateStart: Rule0 = rule('{' ~ ws('{'))
  final protected def templateSeparator: Rule0 = ws('|')
  final protected def templateEnd: Rule0 = rule('}' ~ '}')

  final protected def headerStart: Rule0 = rule('=' ~ ws('='))

  final protected def linkStart: Rule0 = rule('[' ~ ws('['))
  final protected def linkSeparator: Rule0 = rule('|')
  final protected def linkEnd: Rule0 = rule(']' ~ ']')

  final protected def functionStart: Rule0 = rule('{' ~ '{' ~ ws('#'))
  final protected def functionNameSeparator: Rule0 = ws(':')
  final protected def functionArgSeparator: Rule0 = ws('|')
  final protected def functionEnd: Rule0 = rule('}' ~ '}')

  final protected def ws(c: Char): Rule0 = rule(c ~ whiteSpace)
  final protected def whiteSpace: Rule0 = rule(zeroOrMore(whiteSpaceChar))
  final protected def whiteSpaceChar: CharPredicate = CharPredicate(" \n\r\t\f")
}
