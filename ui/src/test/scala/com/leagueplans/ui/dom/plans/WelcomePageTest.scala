package com.leagueplans.ui.dom.plans

import com.leagueplans.codec.Encoding
import com.leagueplans.ui.dom.plans.form.PlanFileImport.Selection
import com.leagueplans.ui.storage.model.PlanExport
import org.scalajs.dom.File
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

final class WelcomePageTest extends AnyFreeSpec with Matchers {
  "WelcomePage" - {
    "asking for a file to import" - {
      val file = File(js.Array("contents"), "route.plan")
      val readable = Selection.Readable(file, PlanExport(Encoding.I32(1), Encoding.I32(1), Encoding.I32(1), Map.empty))

      "names the file while it's read, then while it's imported" in {
        WelcomePage.importPrompt(Selection.Reading(file), isImporting = false) shouldEqual "Reading route.plan…"
        WelcomePage.importPrompt(readable, isImporting = true) shouldEqual "Importing route.plan…"
      }

      "asks for another once an import has failed" in {
        WelcomePage.importPrompt(readable, isImporting = false) shouldEqual "Drop it here"
      }

      "asks for a file when there's none that can be read" in {
        WelcomePage.importPrompt(Selection.Nothing, isImporting = false) shouldEqual "Drop it here"
        WelcomePage.importPrompt(Selection.Unreadable(file, "Too big"), isImporting = false) shouldEqual "Drop it here"
      }
    }
  }
}
