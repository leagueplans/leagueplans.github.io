package com.leagueplans.ui.dom.footer

import com.leagueplans.ui.dom.DevMode
import com.leagueplans.ui.model.HelpContact
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.client.ProjectionClient
import com.leagueplans.ui.storage.client.StorageClient
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.dom.form.Select
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freebrands.FreeBrands
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.api.{L, optionToModifier, textToTextNode}
import org.scalajs.dom.window
import com.raquo.laminar.nodes.ReactiveHtmlElement
import org.scalajs.dom.HTMLParagraphElement

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object Footer {
  def apply(statusTracker: StatusTracker, tooltip: Tooltip): L.HtmlElement =
    L.footerTag(
      L.cls(Styles.footer),
      L.sectionTag(
        L.cls(Styles.attributions),
        jagexAttribution,
        wikiAttribution
      ),
      feedback(tooltip),
      L.sectionTag(
        L.cls(Styles.statuses),
        // Pages that are otherwise hard to get to, which are easy to forget about
        Option.when(DevMode.isOn)(
          Select.dropdown[Option[DevMode.Page]](
            Signal.fromValue(List(Select.Group(
              None,
              Select.Opt(None, "Dev pages…") +: DevMode.Page.values.toList.map(page => Select.Opt(Some(page), page.label))
            ))),
            value = Signal.fromValue(None),
            onPick = Observer(_.foreach(page => window.location.href = DevMode.url(page))),
            ariaLabel = Some("Show a page, for development")
          ).amend(L.cls(Styles.devPages))
        ),
        toStatus("Rendering", id = ProjectionClient.projectionStatusKey, statusTracker, tooltip),
        toStatus("File system", id = StorageClient.statusKey, statusTracker, tooltip),
        toStatus("Error detection", id = ProjectionClient.errorDetectionStatusKey, statusTracker, tooltip)
      )
    )

  private val jagexAttribution: ReactiveHtmlElement[HTMLParagraphElement] =
    L.p(
      L.cls(Styles.attribution),
      "Created using IP belonging to ",
      attributionLink("https://www.jagex.com/", "Jagex"),
      ". Not endorsed by or affiliated with Jagex.",
    )

  private val wikiAttribution: ReactiveHtmlElement[HTMLParagraphElement] =
    L.p(
      L.cls(Styles.attribution),
      "Game data adapted from the ",
      attributionLink("https://oldschool.runescape.wiki/", "OSRS Wiki"),
      ", licensed under ",
      attributionLink("https://creativecommons.org/licenses/by-nc-sa/3.0/", "CC BY-NC-SA 3.0"),
      "."
    )

  private def attributionLink(link: String, display: String): L.Anchor =
    L.a(
      L.cls(Styles.attributionLink),
      L.href(link),
      L.target("_blank"),
      display
    )

  private def feedback(tooltip: Tooltip): ReactiveHtmlElement[HTMLParagraphElement] =
    L.p(
      L.cls(Styles.feedback),
      FontAwesome.icon(FreeBrands.faDiscord).amend(L.svg.cls(Styles.discordIcon)),
      L.span(L.cls(Styles.handle), HelpContact.discordHandle),
      " for feedback",
      L.a(
        L.cls(Styles.donationLink),
        L.href("https://buymeacoffee.com/leagueplans"),
        L.aria.label("Support the developer"),
        L.target("_blank"),
        FontAwesome.icon(FreeSolid.faHandHoldingHeart).amend(L.svg.cls(Styles.donationIcon)),
        tooltip.register(
          L.span(L.cls(Styles.donationTooltip), "Support the developer"),
          FloatingConfig.basicTooltip(Placement.top)
        )
      )
    )

  private def toStatus(
    label: String,
    id: String,
    tracker: StatusTracker,
    tooltip: Tooltip
  ): L.Div =
    Status(
      label,
      tracker.getWithDefault(id, default = StatusTracker.Status.Idle),
      tooltip
    ).amend(L.cls(Styles.status))

  @js.native @JSImport("/styles/footer/footer.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val footer: String = js.native

    val attributions: String = js.native
    val devPages: String = js.native
    val attribution: String = js.native
    val attributionLink: String = js.native

    val feedback: String = js.native
    val discordIcon: String = js.native
    val handle: String = js.native

    val donationLink: String = js.native
    val donationIcon: String = js.native
    val donationTooltip: String = js.native

    val statuses: String = js.native
    val status: String = js.native
  }
}
