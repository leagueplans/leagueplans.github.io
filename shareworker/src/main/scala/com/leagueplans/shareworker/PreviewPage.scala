package com.leagueplans.shareworker

/** The page that a share link leads to. Sites such as Discord read it to describe the link, and browsers
  * go straight on to the app. */
object PreviewPage {
  private val maxNameLength = 80

  /** @param planName was written by whoever shared the plan, so could be anything
    * @param destination opens the plan in the app
    */
  def apply(planName: String, destination: String): String = {
    val title = escape(s"OSRS plan: ${shorten(planName)}")
    val link = escape(destination)
    s"""<!DOCTYPE html>
       |<html lang="en">
       |<head>
       |<meta charset="utf-8">
       |<title>$title</title>
       |<meta name="robots" content="noindex">
       |<meta property="og:title" content="$title">
       |<meta property="og:site_name" content="OSRS Route Planner">
       |<meta http-equiv="refresh" content="0; url=$link">
       |</head>
       |<body><p><a href="$link">Open this plan in the OSRS Route Planner</a></p></body>
       |</html>
       |""".stripMargin
  }

  // By code point, so as not to cut an emoji in half
  private def shorten(name: String): String =
    if (name.codePointCount(0, name.length) <= maxNameLength) name
    else s"${name.substring(0, name.offsetByCodePoints(0, maxNameLength - 1))}…"

  private def escape(text: String): String =
    text.flatMap {
      case '&' => "&amp;"
      case '<' => "&lt;"
      case '>' => "&gt;"
      case '"' => "&quot;"
      case '\'' => "&#39;"
      case c => c.toString
    }
}
