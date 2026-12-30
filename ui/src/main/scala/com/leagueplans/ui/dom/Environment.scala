package com.leagueplans.ui.dom

import org.scalajs.dom.window

/** Where the site is being served from */
enum Environment {
  case Live
  /** This machine, by Vite */
  case Local
  /** A pull request's version of the site, which only the maintainer can open */
  case Preview
}

object Environment {
  // Tests have no window
  lazy val current: Environment =
    of(window.location.hostname)

  private[dom] def of(hostname: String): Environment =
    if (hostname == "localhost") Local
    else if (hostname.endsWith(".dev.leagueplans.com")) Preview
    else Live
}
