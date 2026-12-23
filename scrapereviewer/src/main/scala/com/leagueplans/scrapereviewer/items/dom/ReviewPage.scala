package com.leagueplans.scrapereviewer.items.dom

import com.leagueplans.scrapeapplier.items.ReviewDecisions
import com.leagueplans.scrapereviewer.filesystem.PickedDirectory
import com.leagueplans.scrapereviewer.items.ReviewInputs
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.L

private[scrapereviewer] object ReviewPage {
  def apply(): L.Div = {
    val loaded = Var(Option.empty[(PickedDirectory, ReviewInputs, ReviewDecisions)])

    L.div(
      L.child <-- loaded.signal.map {
        case None => LoadScreen(loaded.someWriter)
        case Some((root, inputs, decisions)) => ReviewScreen(root, inputs, decisions)
      }
    )
  }
}
