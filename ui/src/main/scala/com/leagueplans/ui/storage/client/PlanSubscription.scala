package com.leagueplans.ui.storage.client

import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.storage.client.PlanSubscription.Message
import com.leagueplans.ui.storage.model.{CompletionUpdate, LamportTimestamp, PlanID, Rename, StepUpdates}
import com.leagueplans.ui.storage.model.errors.{FileSystemError, UpdateError}
import com.leagueplans.uicommon.utils.airstream.ObservableOps.withKillSwitch
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.ownership.{ManualOwner, Subscription}
import com.raquo.airstream.state.Var

import scala.collection.mutable

object PlanSubscription {
  enum Message {
    case Done
    /** The plan was opened by another version of the app, which now owns it */
    case TakenOver
    case Update(lamport: LamportTimestamp, data: StepUpdates | Plan.Settings | Rename | CompletionUpdate)
    case UpdateSuccessful(lamport: LamportTimestamp)
    case UpdateFailed(lamport: LamportTimestamp, reason: UpdateError)
    /** Nothing more can be saved, whichever plan it's for */
    case Lost(reason: UpdateError)
  }

  /** The plan was opened by another version of the app, which now owns it */
  case object TakenOver extends Status.Problem {
    val reason: String =
      "This plan has been opened in a tab running a different version of the site. " +
        "Reload this page to continue editing your plan."
  }

  /** A change to the plan didn't fit in the space that the browser has for the site */
  case object OutOfSpace extends Status.Problem {
    val reason: String = FileSystemError.OutOfSpace.message
  }
}

final class PlanSubscription(
  val planID: PlanID,
  initialLamport: LamportTimestamp,
  messages: EventStream[Message],
  save: (LamportTimestamp, StepUpdates | Plan.Settings | Rename | CompletionUpdate) => ?,
  unsubscribe: () => ?
) extends AutoCloseable {
  private var currentLamport = initialLamport
  private val internalStatus = Var[Status](Status.Idle)

  // The page takes a while to start listening, as it waits for the game data to load. Changes made
  // in other tabs meanwhile are kept until then, or this tab would go on without them.
  private val early = mutable.ListBuffer.empty[Message]
  private var earlyListener = Option[Subscription](messages.foreach(early += _)(using new ManualOwner))
  private val takeEarly: EventStream[Message] =
    EventStream.fromValue((), emitOnce = true).flatMapSwitch { _ =>
      stopKeepingEarly()
      EventStream.fromSeq(early.toList, emitOnce = true)
    }

  private val upstream = EventStream.merge(takeEarly, messages).withKillSwitch(resetOnStop = false)
  private val upstreamKillSwitch = upstream.killSwitch

  /** Once the subscription has a problem, it stops for good */
  val status: Signal[Status] = internalStatus.signal.distinct

  val updates: EventStream[StepUpdates | Plan.Settings | Rename | CompletionUpdate] =
    upstream.collect(Function.unlift {
      case Message.Done =>
        // Sent to every tab with the plan open when a change made in one of them can't be saved
        upstreamKillSwitch.kill()
        internalStatus.set(Status.Failed("A change made to this plan in another tab couldn't be saved."))
        None

      case Message.TakenOver =>
        upstreamKillSwitch.kill()
        internalStatus.set(PlanSubscription.TakenOver)
        None

      case Message.Update(lamport, update) =>
        if (lamport == currentLamport.increment) {
          currentLamport = lamport
          internalStatus.set(Status.Idle)
          Some(update)
        } else {
          UpdateError.OutOfSync.log(s"apply a change from another tab ([$lamport] after [$currentLamport]) to plan [$planID]")
          fail(UpdateError.OutOfSync)
          None
        }
        
      case Message.UpdateSuccessful(lamport) =>
        if (lamport == currentLamport) internalStatus.set(Status.Idle)
        None
        
      case Message.UpdateFailed(_, reason) =>
        fail(reason)
        None

      case Message.Lost(reason) =>
        fail(reason)
        None
    })

  def save(update: StepUpdates | Plan.Settings | Rename | CompletionUpdate): Unit =
    ifRunning { _ =>
      currentLamport = currentLamport.increment
      save(currentLamport, update)
      Status.Busy
    }

  def close(): Unit =
    ifRunning { _ =>
      unsubscribe()
      stopKeepingEarly()
      upstreamKillSwitch.kill()
      Status.Failed("Subscription closed")
    }

  private def stopKeepingEarly(): Unit = {
    earlyListener.foreach(_.kill())
    earlyListener = None
  }
  
  private def fail(cause: UpdateError): Unit =
    ifRunning { _ =>
      unsubscribe()
      upstreamKillSwitch.kill()
      cause match {
        case UpdateError.FileSystem(FileSystemError.OutOfSpace) => PlanSubscription.OutOfSpace
        case _ => Status.Failed(cause.message)
      }
    }

  private def ifRunning(f: Status.Idle.type | Status.Busy.type => Status): Unit =
    internalStatus.update {
      case status @ (Status.Idle | Status.Busy) => f(status)
      case stopped: Status.Problem => stopped
    }
}
