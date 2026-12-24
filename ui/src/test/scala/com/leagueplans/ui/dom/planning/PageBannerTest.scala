package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.dom.planning.PageBanner.Reason
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.storage.client.PlanSubscription
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PageBannerTest extends AnyFreeSpec with Matchers {
  "PageBanner" - {
    "shows nothing while everything works" in {
      List(Status.Idle, Status.Busy).map(PageBanner.reasonFor(_, siteUpdated = false)) shouldBe List(None, None)
    }

    "says that the site has been updated" in {
      List(Status.Idle, Status.Busy).map(PageBanner.reasonFor(_, siteUpdated = true)) shouldBe
        List.fill(2)(Some(Reason.SiteUpdated))
    }

    "says that changes can't be saved over anything else" in {
      List(false, true).foreach { siteUpdated =>
        PageBanner.reasonFor(Status.Failed("broken"), siteUpdated) shouldBe Some(Reason.LostConnection("broken"))
        PageBanner.reasonFor(PlanSubscription.TakenOver, siteUpdated) shouldBe Some(Reason.TakenOver)
      }
    }
  }
}
