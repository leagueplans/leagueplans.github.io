package com.leagueplans.scraper.wiki.parser

import org.parboiled2.*

/** Whitespace and comments are skipped after a character where they mean nothing. They're kept where they're
  * part of the text that follows, which is in a link and after the end of anything.
  */
trait ControlCharacters { self: Parser =>
  final protected def commentStart: Rule0 = rule("<!--")
  final protected def commentText: Rule0 = rule(zeroOrMore(!"-->" ~ ANY))
  // An unclosed comment runs to the end of the page, as it does on the wiki
  final protected def commentEnd: Rule0 = rule("-->" | EOI)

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

  final protected def ws(c: Char): Rule0 = rule(c ~ skipped)
  final protected def skipped: Rule0 =
    rule(whiteSpace ~ zeroOrMore(commentStart ~ commentText ~ commentEnd ~ whiteSpace))

  /** Any text up to `end`, without its comments */
  final protected def textUntil(end: () => Rule0): Rule1[String] =
    rule(
      zeroOrMore(
        (commentStart ~ commentText ~ commentEnd ~ push("")) |
          capture(oneOrMore(!(commentStart | end()) ~ ANY))
      ) ~> ((parts: Seq[String]) => parts.mkString)
    )

  final protected def whiteSpace: Rule0 = rule(zeroOrMore(whiteSpaceChar))
  final protected def whiteSpaceChar: CharPredicate = CharPredicate(" \n\r\t\f")
}
