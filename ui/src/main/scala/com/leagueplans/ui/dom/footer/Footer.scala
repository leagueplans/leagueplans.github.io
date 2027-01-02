package com.leagueplans.ui.dom.footer

import com.leagueplans.ui.dom.plans.PlanManager
import com.leagueplans.ui.dom.{DevMode, Environment, PullRequest}
import com.leagueplans.ui.model.HelpContact
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.client.ProjectionClient
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.dom.form.Select
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.api.{L, optionToModifier, textToTextNode}
import org.scalajs.dom.window

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object Footer {
  def apply(statusTracker: StatusTracker, manager: PlanManager, toastPublisher: ToastHub.Publisher): L.HtmlElement =
    L.footerTag(
      L.cls(Styles.footer),
      credits,
      L.child.maybe <-- PullRequest.previewed.map(_.map(preview)),
      Option.when(Environment.current == Environment.Preview)(
        L.child.maybe <-- TestPlans(manager, toastPublisher).map(_.map(_.amend(L.cls(Styles.devMenu))))
      ),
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
        ).amend(L.cls(Styles.devMenu))
      ),
      PlanProblems(
        projection = statusTracker.getWithDefault(ProjectionClient.projectionStatusKey),
        check = statusTracker.getWithDefault(ProjectionClient.errorDetectionStatusKey)
      ),
      L.span(HelpContact.description),
      donate
    )

  /** The first two sentences are the credit that Jagex's policy asks for */
  private def credits: L.HtmlElement =
    L.p(
      L.cls(Styles.credits),
      "Created using intellectual property belonging to Jagex Limited under the terms of Jagex's ",
      link("https://legal.jagex.com/docs/policies/fan-content-policy", "Fan Content Policy"),
      ". This content is not endorsed by or affiliated with Jagex. Game data adapted from the ",
      link("https://oldschool.runescape.wiki/", "OSRS Wiki"),
      " (",
      link("https://creativecommons.org/licenses/by-nc-sa/3.0/", "CC BY-NC-SA 3.0"),
      "). ",
      // Made by the production build: see vite.config.js
      link("/licences.md", "Licences")
    )

  private def preview(pullRequest: PullRequest): L.HtmlElement =
    L.span("Preview of ", link(pullRequest.url, s"#${pullRequest.number}"), s" at ${pullRequest.shortCommit}")

  private def link(url: String, text: String): L.Anchor =
    L.a(L.cls(Styles.link), L.href(url), L.target("_blank"), text)

  private def donate: L.Anchor =
    L.a(
      L.cls(Styles.donate),
      L.href("https://buymeacoffee.com/leagueplans"),
      L.target("_blank"),
      FontAwesome.icon(FreeSolid.faHeart),
      "Donate"
    )

  @js.native @JSImport("/styles/footer/footer.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val footer: String = js.native
    val credits: String = js.native
    val link: String = js.native
    val devMenu: String = js.native
    val donate: String = js.native
  }
}
