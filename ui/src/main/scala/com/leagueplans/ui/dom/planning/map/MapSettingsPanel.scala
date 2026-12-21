package com.leagueplans.ui.dom.planning.map

import com.leagueplans.uicommon.dom.Button
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The map's settings, opened from the button over the map. Each change applies and is saved
  * straight away. */
object MapSettingsPanel {
  def apply(settings: Var[MapSettings]): L.Div =
    L.div(
      L.cls(Styles.panel),
      L.div(L.cls(Styles.title), "Map settings"),
      field(
        "map-settings-ahead",
        "Show next",
        "How far ahead of the focused step the route is drawn.",
        settings,
        MapSettings.stepsRange,
        _.ahead,
        (settings, ahead) => settings.copy(ahead = ahead),
        unit = "steps"
      ),
      field(
        "map-settings-behind",
        "Show previous",
        "How far back from the focused step the route is drawn.",
        settings,
        MapSettings.stepsRange,
        _.behind,
        (settings, behind) => settings.copy(behind = behind),
        unit = "steps"
      ),
      field(
        "map-settings-long-hop",
        "Shorten lines over",
        "Longer moves show only where they leave and arrive.",
        settings,
        MapSettings.longHopRange,
        _.longHop,
        (settings, longHop) => settings.copy(longHop = longHop),
        unit = "tiles"
      ),
      Button(_.handled --> (_ => settings.set(MapSettings.default))).amend(
        L.cls(Styles.reset),
        L.disabled <-- settings.signal.map(_ == MapSettings.default),
        "Reset to defaults"
      )
    )

  private def field(
    id: String,
    label: String,
    help: String,
    settings: Var[MapSettings],
    range: Range,
    get: MapSettings => Int,
    set: (MapSettings, Int) => MapSettings,
    unit: String
  ): L.Div =
    L.div(
      L.cls(Styles.field),
      L.label(L.cls(Styles.label), L.forId(id), label),
      L.div(
        L.cls(Styles.control),
        L.input(
          L.cls(Styles.input),
          L.idAttr(id),
          L.typ("number"),
          L.minAttr(range.start.toString),
          L.maxAttr(range.last.toString),
          L.value <-- settings.signal.map(get(_).toString),
          // Applied when the box is left or Enter pressed, rather than at every keystroke. The box
          // then shows what was applied, which differs from what was typed when that was out of
          // range or not a number.
          L.inContext(input =>
            L.onChange.mapToValue --> { text =>
              text.trim.toIntOption.foreach(value => settings.update(set(_, MapSettings.clamp(value, range))))
              input.ref.value = get(settings.now()).toString
            }
          )
        ),
        L.span(L.cls(Styles.unit), unit)
      ),
      L.div(L.cls(Styles.help), help)
    )

  @js.native @JSImport("/styles/planning/map/mapSettingsPanel.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val panel: String = js.native
    val title: String = js.native
    val field: String = js.native
    val label: String = js.native
    val control: String = js.native
    val input: String = js.native
    val unit: String = js.native
    val help: String = js.native
    val reset: String = js.native
  }
}
