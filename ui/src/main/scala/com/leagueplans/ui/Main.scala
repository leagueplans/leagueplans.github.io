package com.leagueplans.ui

import com.leagueplans.ui.dom.Bootstrap
import com.leagueplans.ui.dom.browser.{BrowserCheck, BrowserProblemPage}
import com.raquo.laminar.api.{L, eventPropToProcessor}
import com.raquo.laminar.nodes.RootNode
import org.scalajs.dom.document

@main
def main(): Unit =
  L.documentEvents(_.onDomContentLoaded).foreach { _ =>
    val problem = BrowserCheck()
    // index.html shows this until the app can show its own loading screen
    Option(document.getElementById("startup")).foreach(_.remove())
    problem match {
      case None => startPlanner()
      case Some(problem) => showProblem(problem)
    }
  }(using L.unsafeWindowOwner): Unit

private def startPlanner(): Unit =
  L.render(document.body, Bootstrap()): Unit

private def showProblem(problem: BrowserCheck.Problem): Unit = {
  lazy val page: RootNode =
    L.render(document.body, BrowserProblemPage(problem, onContinue = () => {
      BrowserCheck.dismissPhone()
      page.unmount()
      startPlanner()
    }))
  page: Unit
}
