package com.leagueplans.ui.projection.client

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Plan, Step}
import com.leagueplans.ui.model.player.ViewerAccount
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.model.{Projection, StepError, StepLoop, StepTiming}
import com.leagueplans.ui.projection.worker.ProjectionProtocol
import com.leagueplans.ui.projection.worker.ProjectionProtocol.{Inbound, Outbound}
import com.leagueplans.ui.wrappers.workers.WorkerFactory
import com.leagueplans.uicommon.facades.workers.Worker
import com.leagueplans.uicommon.wrappers.workers.MessagePortClient
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.{StrictSignal, Var}
import org.scalajs.dom.{ErrorEvent, console}

import scala.concurrent.duration.Duration

object ProjectionClient {
  val projectionStatusKey = "projection-client-projection"
  val errorDetectionStatusKey = "projection-client-error-detection"

  /** The plan has been checked, and has problems, as opposed to the check itself failing */
  case object ProblemsFound extends StatusTracker.Status.Problem {
    val reason: String = "Problems found"
  }

  // Given to the first plan that's opened
  private var spareWorker = Option.empty[Worker]

  /** Starts the worker for the first plan ahead of time. That takes a while, as it reads its own copy of
    * the game data, and until it's done the plan shows the character that it starts with. */
  def prepare(): Unit = {
    val worker = WorkerFactory.projectionWorker()
    spareWorker = Some(worker)
    // Such as when its script or the game data couldn't be loaded. The plan then tries again with a new one.
    worker.addEventListener[ErrorEvent]("error", _ => spareWorker = spareWorker.filterNot(_ == worker))
  }

  private def takeWorker(): Worker = {
    val worker = spareWorker.getOrElse(WorkerFactory.projectionWorker())
    spareWorker = None
    worker
  }

  /** @param initialAccount what's true of the viewer's account, which applies to every plan */
  def apply(
    initialPlan: Forest[Step.ID, Step],
    initialSettings: Plan.Settings,
    initialAccount: ViewerAccount,
    retiredItems: RetiredItems
  ): ProjectionClient = {
    val worker = takeWorker()
    val port = MessagePortClient[Inbound, Outbound](worker)
    port.send(Inbound.Initialise(id = 0L, initialPlan, initialSettings, initialAccount))

    new ProjectionClient(
      port,
      Var(Projection(initialAccount.applyTo(retiredItems.replaceMerged(initialSettings.initialPlayer)))).distinct,
      _stepsWithErrors = Var(Map.empty).distinct,
      _loops = Var(Map.empty).distinct,
      _timings = Var(Map.empty).distinct,
      _endTime = Var(Duration.Zero).distinct,
      Var(StatusTracker.Status.Busy).distinct,
      Var(StatusTracker.Status.Busy).distinct,
      lastSentID = 0L,
      lastReceivedProjectionID = None,
      lastReceivedErrorID = None,
      lastSettledErrorDetectionStatus = StatusTracker.Status.Idle,
      WorkerFailure.of(worker, () => WorkerFailure.fetchStatus(WorkerFactory.projectionWorkerURL))
    )
  }
}

/** @param failure why the worker can't start, if it can't */
final class ProjectionClient(
  port: MessagePortClient[Inbound, Outbound],
  _projection: Var[Projection],
  _stepsWithErrors: Var[Map[Step.ID, List[StepError]]],
  _loops: Var[Map[Step.ID, StepLoop]],
  _timings: Var[Map[Step.ID, StepTiming]],
  _endTime: Var[Duration],
  _projectionStatus: Var[StatusTracker.Status],
  _errorDetectionStatus: Var[StatusTracker.Status],
  private var lastSentID: Long,
  private var lastReceivedProjectionID: Option[Long],
  private var lastReceivedErrorID: Option[Long],
  private var lastSettledErrorDetectionStatus: StatusTracker.Status,
  val failure: Signal[Option[WorkerFailure]]
) {
  export port.close

  port.setMessageHandler {
    case Outbound.Computed(id, res) =>
      if (lastReceivedProjectionID.forall(_ < id)) {
        lastReceivedProjectionID = Some(id)
        _projection.set(res)
      }

      if (lastSentID == id)
        _projectionStatus.set(StatusTracker.Status.Idle)

    case Outbound.ComputeFailed(id, reason) =>
      console.error(s"Failed to compute projection. Reason: $reason")
      if (lastSentID == id)
        _projectionStatus.set(StatusTracker.Status.Failed(reason))

    case Outbound.ErrorsComputed(id, errors, loops, timings, endTime) =>
      if (lastReceivedErrorID.forall(_ < id)) {
        lastReceivedErrorID = Some(id)
        _stepsWithErrors.set(errors)
        _loops.set(loops)
        _timings.set(timings)
        _endTime.set(endTime)
        // Kept even if there's been a change since, as the worker won't look again if that was only to
        // the focus
        lastSettledErrorDetectionStatus =
          if (errors.isEmpty) StatusTracker.Status.Idle else ProjectionClient.ProblemsFound
      }

      if (lastSentID == id)
        _errorDetectionStatus.set(lastSettledErrorDetectionStatus)

    case Outbound.ErrorDetectionSkipped(id) =>
      if (lastSentID == id)
        _errorDetectionStatus.set(lastSettledErrorDetectionStatus)

    case Outbound.ErrorDetectionFailed(id, reason) =>
      console.error(s"Failed to detect step errors. Reason: $reason")
      if (lastSentID == id) {
        val settled = StatusTracker.Status.Failed(reason)
        lastSettledErrorDetectionStatus = settled
        _errorDetectionStatus.set(settled)
      }
  }

  val projection: StrictSignal[Projection] =
    _projection.signal

  val projectionsStatus: StrictSignal[StatusTracker.Status] =
    _projectionStatus.signal

  val errorDetectionStatus: StrictSignal[StatusTracker.Status] =
    _errorDetectionStatus.signal

  val stepsWithErrors: StrictSignal[Map[Step.ID, List[StepError]]] =
    _stepsWithErrors.signal

  /** How each pass of each step that repeats until a condition is met played out */
  val loops: StepLoops =
    StepLoops(_loops.signal)

  val timings: StepTimings =
    StepTimings(_timings.signal, _endTime.signal)

  def initialise(forest: Forest[Step.ID, Step], settings: Plan.Settings, account: ViewerAccount): Unit =
    send(Inbound.Initialise(nextId(), forest, settings, account))

  def applyForestUpdates(updates: List[Forest.Update[Step.ID, Step]]): Unit =
    send(Inbound.ForestUpdated(nextId(), updates))

  def updateSettings(settings: Plan.Settings): Unit =
    send(Inbound.SettingsChanged(nextId(), settings))

  def changeFocus(focusID: Option[Step.ID]): Unit =
    send(Inbound.FocusChanged(nextId(), focusID))

  def updateAccount(account: ViewerAccount): Unit =
    send(Inbound.AccountChanged(nextId(), account))

  private def send(msg: Inbound): Unit = {
    _projectionStatus.set(StatusTracker.Status.Busy)
    msg match {
      case _: Inbound.FocusChanged => // error detection doesn't depend on focus
      case _ => _errorDetectionStatus.set(StatusTracker.Status.Busy)
    }
    port.send(msg)
  }

  private def nextId(): Long = {
    lastSentID += 1
    lastSentID
  }
}
