package com.leagueplans.scraper.wiki.model

/** Where a title leads once the wiki has followed any redirect.
  *
  * @param title    the title of the page it leads to, in the wiki's own spelling
  * @param pageID   the page's ID, if there is a page
  * @param fragment the section of the page a redirect points to, if any
  */
final case class ResolvedTitle(title: String, pageID: Option[Int], fragment: Option[String])
