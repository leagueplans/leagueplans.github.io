package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.dom.planning.PageBanner.Reason
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.projection.client.WorkerFailure
import com.leagueplans.ui.storage.client.PlanSubscription
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PageBannerTest extends AnyFreeSpec with Matchers {
  "PageBanner" - {
    "shows nothing while everything works" in {
      List(Status.Idle, Status.Busy).map(PageBanner.reasonFor(_, projectionFailure = None)) shouldBe List(None, None)
    }

    "says that the site has been updated" in {
      List(Status.Idle, Status.Busy).map(PageBanner.reasonFor(_, Some(WorkerFailure.ScriptMissing))) shouldBe
        List.fill(2)(Some(Reason.SiteUpdated))
    }

    "says that the plan can't be worked out" in {
      PageBanner.reasonFor(Status.Idle, Some(WorkerFailure.NotLoaded)) shouldBe Some(Reason.NotWorkedOut)
    }

    "says that changes can't be saved over anything else" in {
      (None :: WorkerFailure.values.map(Some(_)).toList).foreach { failure =>
        PageBanner.reasonFor(Status.Failed("broken"), failure) shouldBe Some(Reason.LostConnection("broken"))
        PageBanner.reasonFor(PlanSubscription.OutOfSpace, failure) shouldBe Some(Reason.OutOfSpace)
        PageBanner.reasonFor(PlanSubscription.TakenOver, failure) shouldBe Some(Reason.TakenOver)
      }
    }
  }
}
