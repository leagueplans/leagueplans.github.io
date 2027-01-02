package com.leagueplans.scraper.reporter

import com.leagueplans.scraper.wiki.streaming.PageStream
import zio.Chunk

/** What a finished scrape has to say in its report
  *
  * @param errors whatever couldn't be read
  * @param notes anything else, as a section in Markdown
  */
final case class RunResult(errors: Chunk[PageStream.Error], notes: Option[String] = None)
