package com.leagueplans.ui.dom.footer

import com.leagueplans.ui.dom.FetchJson
import com.leagueplans.ui.dom.plans.PlanManager
import com.leagueplans.ui.dom.plans.form.{PlanFileImport, PlanFileReader}
import com.leagueplans.ui.storage.model.PlanExport
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.dom.form.Select
import com.raquo.airstream.core.{EventStream, Observer, Signal}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.laminar.api.{L, enrichSource}
import org.scalajs.dom
import org.scalajs.dom.Blob
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.concurrent.duration.DurationInt
import scala.scalajs.js

/** Offers ready-made plans to try a preview with, as each preview starts with no plans. They're
  * published with it, from `.github/preview/plans`. */
object TestPlans {
  private val directory = "/test-plans"

  def apply(manager: PlanManager, toastPublisher: ToastHub.Publisher): Signal[Option[L.Div]] =
    Signal.fromFuture(FetchJson(s"$directory/index.json"))
      .map(_.flatten.flatMap(_.as[List[String]].toOption).filter(_.nonEmpty))
      .map(_.map(menu(_, manager, toastPublisher)))

  private def menu(fileNames: List[String], manager: PlanManager, toastPublisher: ToastHub.Publisher): L.Div = {
    val picks = EventBus[String]()
    Select.dropdown[Option[String]](
      Signal.fromValue(List(Select.Group(
        None,
        Select.Opt(None, "Add a test plan…") +: fileNames.map(name => Select.Opt(Some(name), name.stripSuffix(".plan.gz")))
      ))),
      value = Signal.fromValue(None),
      onPick = Observer(_.foreach(picks.emit(_))),
      ariaLabel = Some("Add a test plan")
    ).amend(
      picks.events.flatMapSwitch(add(manager, _)) --> Observer[Either[String, Unit]] {
        case Right(()) => ()
        case Left(reason) =>
          toastPublisher.publish(ToastHub.Type.Error, 15.seconds, "Couldn't add the test plan", Some(reason), key = Some("test-plan"))
      }
    )
  }

  /** Saves the plan, which the plan manager then opens */
  private def add(manager: PlanManager, fileName: String): EventStream[Either[String, Unit]] =
    EventStream.fromFuture(fetch(fileName), emitOnce = true).flatMapSwitch {
      case Left(reason) => EventStream.fromValue(Left(reason))
      case Right(file) =>
        PlanFileReader(file)(using PlanExport.fileDecoder).flatMapSwitch {
          case Left(error) => EventStream.fromValue(Left(PlanFileImport.describe(error)))
          case Right(plan) => PlanFileImport.save(manager, plan)
        }
    }

  private def fetch(fileName: String): Future[Either[String, Blob]] =
    dom.fetch(s"$directory/${js.URIUtils.encodeURIComponent(fileName)}").toFuture
      .flatMap(response =>
        if (response.ok) response.blob().toFuture.map(Right(_))
        else Future.successful(Left(s"HTTP ${response.status}"))
      )
      .recover(error => Left(error.getMessage))
}
